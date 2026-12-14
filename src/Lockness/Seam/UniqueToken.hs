{- |
Module      : Lockness.Seam.UniqueToken
Description : The history of a unique token, walked back through a reader
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

A token that exists once on the chain moves only when the output holding it
is spent. Walking back through the one input that held it is therefore
complete by construction: no transaction on the path of the token can be
missed, which a listing of the transactions that touched an asset cannot
promise.

'walkUniqueToken' starts from the live output of the token, from an output
the caller names or from a transaction that spent the token. It reads the
transaction that created the current output, finds among that transaction's
spent inputs the one whose output holds the token, and goes on from there,
until it meets the newest of the checkpoints the caller gave (named as the
intersection) or reaches the transaction that minted the token. The steps
newer than the intersection come back oldest first, each with its
transaction as received and the two outputs that held the token.

Every read goes through the typed reader, so every answer it uses has
already been checked against the network and the ids it was asked for. The
walk then decodes every transaction it reads in every field its rules name,
whether or not a step needs the field to decide: its spent inputs, the value
of each output it creates and, when it is valid, its mint; one that does not
decode is refused, naming it. A provider that walks lineage is asked for the
lineage of the output being expanded before a creator the walk has neither
read nor been supplied is requested; whatever it returns is kept until used,
and used only as the transaction whose id is the hash of its body, and the
answer is the same as without it.

A walk answers completely or refuses: a refusal never carries part of a
walk, and a missing transaction is never taken for the end of the history.
-}
module Lockness.Seam.UniqueToken
    ( -- * Walking
      walkUniqueToken
    , WalkStart (..)

      -- * What a walk answers
    , WalkAnswer (..)
    , WalkEnd (..)
    , WalkStep (..)

      -- * Why a walk is refused
    , WalkRefusal (..)
    ) where

import Control.Monad (filterM, foldM, unless)
import Crypto.Hash (Blake2b_256, Digest, digestFromByteString, hash)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Traversable (for)
import Data.Word (Word64)
import Lockness.Seam.Body
    ( holdsAsset
    , mintedOf
    , outputsOf
    , spentInputs
    )
import Lockness.Seam.Objects
    ( Asset
    , LineageResult (..)
    , OperationAnswer (..)
    , Output
    , OutputEntry (..)
    , OutputQuery (..)
    , TransactionBody (..)
    , TransactionResult (..)
    , TxId (..)
    , TxInput (..)
    , TxMaterial (..)
    )
import Lockness.Seam.Reader
    ( ReadRefusal
    , Reader
    , atTip
    , lineage
    , outputs
    , readerWalksLineage
    , transactions
    )

-- | Where a walk starts.
data WalkStart
    = -- | The one live output that holds the token, read at the tip.
      FromLiveOutput
    | -- | An output that holds the token, named by the caller.
      FromOutput TxInput
    | {- | A transaction that spent the token. It may have burned it: then
      its step has no created output.
      -}
      FromTransaction TxId
    deriving stock (Eq, Show)

-- | One transaction of the history of the token.
data WalkStep
    = -- | The constructor of the step type.
      WalkStep
      { stepTransaction :: TxId
    -- ^ the transaction
      , stepMaterial :: TxMaterial
    -- ^ the transaction as the provider supplied it
      , stepSpent :: Maybe OutputEntry
    -- ^ the output that held the token and that it spent; absent at the mint
      , stepCreated :: Maybe OutputEntry
    -- ^ the output it created that holds the token; absent when it burned the token
      }
    deriving stock (Eq, Show)

-- | Where a walk ended.
data WalkEnd
    = -- | The newest checkpoint that is still on the chain.
      Intersection TxInput
    | -- | No checkpoint was met: the walk reached the mint of the token.
      NoIntersection
    deriving stock (Eq, Show)

{- | The answer of a walk. With an intersection the steps are exactly the
transactions after it, the one that spent it first and none when the start
is the intersection; without one the first step is the mint.
-}
data WalkAnswer
    = -- | The constructor of the answer type.
      WalkAnswer
      { walkEnd :: WalkEnd
    -- ^ where the walk ended
      , walkSteps :: [WalkStep]
    -- ^ the steps, oldest first
      }
    deriving stock (Eq, Show)

-- | Why a walk has no answer.
data WalkRefusal
    = -- | Several live outputs hold the token: all of them.
      SeveralLiveOutputs (NonEmpty TxInput)
    | -- | No live output holds the token.
      NoLiveOutput
    | -- | The output a start names, or the live output provided, does not hold the token.
      StartWithoutToken TxInput
    | -- | Several inputs of one transaction hold the token: the transaction and all of them.
      SeveralInputsHoldToken TxId (NonEmpty TxInput)
    | -- | Several outputs of one transaction hold the token: the transaction and all of them.
      SeveralOutputsHoldToken TxId (NonEmpty TxInput)
    | -- | No input of the transaction holds the token and it does not mint it.
      TokenWithoutOrigin TxId
    | -- | The provider did not supply a transaction the walk needs.
      TransactionNotSupplied TxId
    | -- | The material of a transaction does not decode, or it has no output at the index referenced; the reason says which.
      UndecodableTransaction TxId Text
    | -- | A read was refused, with the reader's refusal.
      ReaderRefused ReadRefusal
    deriving stock (Eq, Show)

-- | A walk in progress: reads that may refuse.
newtype Walk a = Walk {runWalk :: IO (Either WalkRefusal a)}

instance Functor Walk where
    fmap f (Walk m) = Walk (fmap (fmap f) m)

instance Applicative Walk where
    pure = Walk . pure . Right
    Walk f <*> Walk a =
        Walk (f >>= either (pure . Left) (\g -> fmap (fmap g) a))

instance Monad Walk where
    Walk m >>= k = Walk (m >>= either (pure . Left) (runWalk . k))

refuse :: WalkRefusal -> Walk a
refuse = Walk . pure . Left

-- | A read of the reader: its refusal ends the walk.
reading :: IO (Either ReadRefusal a) -> Walk a
reading = Walk . fmap (either (Left . ReaderRefused) Right)

{- | What the walk has: the transactions it has read, by id, and every
material a lineage answer supplied, kept until what it supplied is used.
-}
data Known = Known
    { knownRead :: Map TxId TxMaterial
    , knownSupplied :: [TxMaterial]
    }

-- | Nothing read and nothing supplied.
noneKnown :: Known
noneKnown = Known Map.empty []

{- | Walk the history of the token of an asset, from a start back to the
newest of the checkpoints that is on the chain, or to the mint.

The checkpoints are output references of the token, newest first. A
checkpoint is met when an output on the path is that reference, and the
newest one on the chain is the one met whatever the order given; one that is
not on the path (a rolled-back one) is passed. The walk stores nothing.
-}
walkUniqueToken
    :: Reader p
    -> Asset
    -> WalkStart
    -> [TxInput]
    -> IO (Either WalkRefusal WalkAnswer)
walkUniqueToken reader asset start checkpoints = runWalk $ case start of
    FromLiveOutput -> do
        found <- reading (outputs reader atTip (QueryAsset asset))
        case map entryInput (answerValue found) of
            [] -> refuse NoLiveOutput
            [one] -> fromOutput one
            several -> refuse (SeveralLiveOutputs (NE.fromList several))
    FromOutput current -> fromOutput current
    FromTransaction txid -> fromTransaction txid
  where
    frontier = map inputTxId checkpoints

    met ref = ref `elem` checkpoints

    -- the start is an output that holds the token
    fromOutput current
        | met current = pure (WalkAnswer (Intersection current) [])
        | otherwise = do
            known <-
                fetch reader frontier (Just current) [inputTxId current] noneKnown
            descend known [] current

    -- the creator of an output that holds the token is read and expanded
    descend known newer current = do
        let creator = inputTxId current
        material <- readTx known creator
        out <- outputAt creator material (inputIndex current)
        held <- holds creator out
        unless held (refuse (StartWithoutToken current))
        created <- outputsFor creator material
        holding <- filterM (holds creator . snd) created
        case holding of
            _ : _ : _ -> refuse (severalOutputs creator holding)
            _ ->
                stepOf
                    known
                    newer
                    creator
                    material
                    (Just (OutputEntry current out))
                    (Just current)

    fromTransaction txid = do
        known <- fetch reader frontier Nothing [txid] noneKnown
        material <- readTx known txid
        created <- outputsFor txid material
        held <- filterM (holds txid . snd) created
        case held of
            [] -> stepOf known [] txid material Nothing Nothing
            [(index, out)]
                | met ref -> pure (WalkAnswer (Intersection ref) [])
                | otherwise ->
                    stepOf
                        known
                        []
                        txid
                        material
                        (Just (OutputEntry ref out))
                        (Just ref)
              where
                ref = TxInput txid index
            several -> refuse (severalOutputs txid several)

    {- the step of a transaction: the output it spent that holds the token,
    found among the creators of its spent inputs, read in one batch -}
    stepOf known newer txid material created from = do
        spent <- nub <$> inputsFor txid material
        known' <-
            fetch reader frontier from (map inputTxId spent) known
        holders <- fmap concat . for spent $ \input -> do
            let creator = inputTxId input
            creating <- readTx known' creator
            out <- outputAt creator creating (inputIndex input)
            held <- holds creator out
            pure [OutputEntry input out | held]
        case holders of
            [] -> do
                minted <- mintedFor asset txid material
                if minted > 0
                    then
                        pure
                            ( WalkAnswer
                                NoIntersection
                                (WalkStep txid material Nothing created : newer)
                            )
                    else refuse (TokenWithoutOrigin txid)
            [one] ->
                let older = WalkStep txid material (Just one) created : newer
                in  if met (entryInput one)
                        then pure (WalkAnswer (Intersection (entryInput one)) older)
                        else descend known' older (entryInput one)
            several ->
                refuse
                    ( SeveralInputsHoldToken
                        txid
                        (NE.fromList (map entryInput several))
                    )

    -- a transaction the walk reads is decoded in every field its rules name,
    -- whether or not the step needs the field to decide: its spent inputs, the
    -- value of each output it creates and, when it is valid, its mint
    readTx known txid = do
        material <- supplied known txid
        _ <- inputsFor txid material
        created <- outputsFor txid material
        mapM_ (holds txid . snd) created
        _ <- mintedFor asset txid material
        pure material

    holds txid out = case holdsAsset asset out of
        Left e -> refuse (UndecodableTransaction txid ("output: " <> e))
        Right held -> pure held

-- | A transaction the walk has read, or the refusal that it was not supplied.
supplied :: Known -> TxId -> Walk TxMaterial
supplied known txid =
    maybe
        (refuse (TransactionNotSupplied txid))
        pure
        (Map.lookup txid (knownRead known))

undecodable :: TxId -> Either Text a -> Walk a
undecodable txid = either (refuse . UndecodableTransaction txid) pure

outputsFor :: TxId -> TxMaterial -> Walk [(Word64, Output)]
outputsFor txid = undecodable txid . outputsOf

inputsFor :: TxId -> TxMaterial -> Walk [TxInput]
inputsFor txid = undecodable txid . spentInputs

mintedFor :: Asset -> TxId -> TxMaterial -> Walk Integer
mintedFor asset' txid = undecodable txid . mintedOf asset'

-- | The output a transaction created at an index.
outputAt :: TxId -> TxMaterial -> Word64 -> Walk Output
outputAt txid material index = do
    created <- outputsFor txid material
    case lookup index created of
        Just out -> pure out
        Nothing ->
            refuse
                ( UndecodableTransaction
                    txid
                    ("no output at index " <> T.pack (show index))
                )

{- | Read the transactions of the given ids that are not known yet, in one
request; a provider that walks lineage is asked first, and what it returns
is used only as the transaction whose id is the hash of its body.
-}
fetch
    :: Reader p
    -> [TxId]
    -> Maybe TxInput
    -> [TxId]
    -> Known
    -> Walk Known
fetch reader frontier from ids known
    | null unseen = pure known
    | null remaining = pure kept
    | otherwise = do
        afterLineage <- case from of
            Just current | readerWalksLineage reader -> do
                answered <- reading (lineage reader current frontier)
                pure $ case answerValue answered of
                    LineageWalk materials ->
                        adopt
                            remaining
                            materials
                            kept{knownSupplied = knownSupplied kept <> materials}
                    LineageNotFound -> kept
            _ -> pure kept
        case NE.nonEmpty
            (filter (`Map.notMember` knownRead afterLineage) remaining) of
            Nothing -> pure afterLineage
            Just asked -> do
                answered <- reading (transactions reader asked)
                foldM
                    place
                    afterLineage
                    (zip (NE.toList asked) (NE.toList (answerValue answered)))
  where
    unseen = nub (filter (`Map.notMember` knownRead known) ids)
    -- what an earlier lineage answer supplied is used before anything is asked
    kept = adopt unseen (knownSupplied known) known
    remaining = filter (`Map.notMember` knownRead kept) unseen
    place found (txid, result) = case result of
        TransactionFound material ->
            pure found{knownRead = Map.insert txid material (knownRead found)}
        TransactionNotFound -> refuse (TransactionNotSupplied txid)

{- | The material among the given that is the transaction of each id wanted:
material that is not the transaction of any id wanted is not used.
-}
adopt :: [TxId] -> [TxMaterial] -> Known -> Known
adopt wanted materials known = foldl' take' known wanted
  where
    take' found txid@(TxId bytes) =
        case [m | m <- materials, Just (hashOf m) == digestFromByteString bytes] of
            m : _ -> found{knownRead = Map.insert txid m (knownRead found)}
            [] -> found
    hashOf m = case txBody m of
        TransactionBody body -> hash body :: Digest Blake2b_256

-- | Several outputs of a transaction hold the token: the transaction and all of them.
severalOutputs :: TxId -> [(Word64, Output)] -> WalkRefusal
severalOutputs txid held =
    SeveralOutputsHoldToken
        txid
        (NE.fromList [TxInput txid index | (index, _) <- held])
