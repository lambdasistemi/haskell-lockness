{-# LANGUAGE DataKinds #-}
{-# LANGUAGE RankNTypes #-}

{- |
Module      : Lockness.UniqueToken.Chain
Description : A chain of transactions that moves one token, and a provider that serves it
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The world the walk of a unique token is tested in when no recording is
needed. Every transaction is built item by item by "Lockness.Seam.Build",
with the bytes of each of its outputs kept as written; a provider over a
ledger of these transactions counts what it is asked; the checker of
'violations' states what every answer of a walk must satisfy, against the
bytes the builder wrote and not against what the walk returned.
-}
module Lockness.UniqueToken.Chain
    ( -- * Building transactions
      Built (..)
    , Recipe (..)
    , InputForm (..)
    , plain
    , build
    , holderOf
    , funding

      -- * The token
    , asset
    , policy
    , tokenName
    , tokenValue
    , tokenOutput
    , mintOfToken

      -- * A chain that moves the token
    , Chain (..)
    , chain
    , chainOracle
    , oracleOfBuilt
    , materialId
    , bodyId
    , liveOf
    , chainMint
    , firstSpend

      -- * A world and its provider
    , World (..)
    , world
    , ledgerOf
    , served
    , walk
    , walkResult
    , Reads (..)
    , readsOf
    , Asked (..)
    , askedOf

      -- * What every answer satisfies
    , Oracle (..)
    , violations
    , owe
    , checkOwed
    , forgetOwed

      -- * Reads at the boundary of the reader
    , tracing
    , entryOf
    ) where

import Control.Monad (unless)
import Crypto.Hash (Blake2b_256, Digest, hash)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef
    ( IORef
    , atomicModifyIORef'
    , newIORef
    , readIORef
    , writeIORef
    )
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Word (Word64)
import Lockness.Seam.Build
import Lockness.Seam.Capability (Profile (..), needNothing)
import Lockness.Seam.Memory
    ( Memory (..)
    , Script (..)
    , layerZeroProfile
    , memory
    , operationOf
    , requestsReceived
    , serving
    )
import Lockness.Seam.Objects
import Lockness.Seam.Provider (Provider (..))
import Lockness.Seam.Reader (Reader, withProvider)
import Lockness.Seam.UniqueToken
import System.IO.Unsafe (unsafePerformIO)
import Test.Hspec (Expectation, expectationFailure)

-- ---------------------------------------------------------------------
-- The token

policy, tokenName :: ByteString
policy = BS.replicate 28 0xaa
tokenName = "unique-token"

-- | The token the chains move.
asset :: Asset
asset = Asset (PolicyId policy) (AssetName tokenName)

{- | A value that holds the token, with decoys beside it: another asset under
the same policy and the same name under another policy, so that only the
exact asset is held. The quantity is written in eight bytes when asked.
-}
tokenValue :: Bool -> ByteString
tokenValue wide =
    assetValue
        (uint 2000000)
        [ (policy, [("other-name", uint 3), (tokenName, quantity)])
        , (BS.replicate 28 0xbb, [(tokenName, uint 4)])
        ]
  where
    quantity = if wide then wideUint 1 else uint 1

{- | A token-holding output in one of four forms: array or map, definite or
indefinite.
-}
tokenOutput :: Int -> ByteString
tokenOutput variant = case variant `mod` 4 of
    0 -> legacyOutput address (tokenValue False) []
    1 ->
        mapOutput
            address
            (tokenValue True)
            [(2, array [uint 1, byteString "datum"])]
    2 ->
        arrayIndefinite
            [byteString address, tokenValue True, byteString (BS.replicate 32 7)]
    _ ->
        mapIndefinite
            [(uint 0, byteString address), (uint 1, tokenValue False)]
  where
    address = BS.replicate 29 0x61

-- | The mint of one token, with other mints beside it.
mintOfToken :: ByteString
mintOfToken =
    mintItem
        [ (policy, [(tokenName, uint 1), ("other-name", uint 2)])
        , (BS.replicate 28 0xcc, [("unrelated", uint 5)])
        ]

-- ---------------------------------------------------------------------
-- Building transactions

-- | How the inputs of a body are written.
data InputForm = AsArray | AsSet | AsIndefiniteArray | AsIndefiniteSet
    deriving stock (Eq, Show)

-- | A transaction to build.
data Recipe = Recipe
    { specInputs :: [TxInput]
    , specForm :: InputForm
    , specOutputs :: [ByteString]
    -- ^ the outputs, as written
    , specMint :: Maybe ByteString
    -- ^ the mint item, when the body has one
    , specValid :: Bool
    , specCollateral :: [TxInput]
    , specReturn :: Maybe ByteString
    -- ^ the collateral return
    , specSalt :: Word64
    -- ^ written as the fee, so that two transactions never share a body
    }

-- | A valid transaction with an array of inputs, no mint and no collateral.
plain :: Word64 -> [TxInput] -> [ByteString] -> Recipe
plain salt ins outs =
    Recipe
        { specInputs = ins
        , specForm = AsArray
        , specOutputs = outs
        , specMint = Nothing
        , specValid = True
        , specCollateral = []
        , specReturn = Nothing
        , specSalt = salt
        }

-- | A transaction as the tests hold it.
data Built = Built
    { builtId :: TxId
    , builtMaterial :: TxMaterial
    , builtOutputs :: [ByteString]
    -- ^ the outputs, as written, in order
    , builtSpends :: [TxInput]
    -- ^ the inputs it spends: its collateral inputs when it is invalid
    , builtCreates :: [(Word64, ByteString)]
    -- ^ the outputs it creates, by index: its collateral return alone when it is invalid
    }

-- | Write a transaction.
build :: Recipe -> Built
build s =
    Built
        { builtId = TxId (BA.convert (hash theBody :: Digest Blake2b_256))
        , builtMaterial =
            TxMaterial
                { txBody = TransactionBody theBody
                , txWitnesses = WitnessSet witnesses
                , txAuxiliary = auxiliary
                , txValid = specValid s
                }
        , builtOutputs = specOutputs s
        , builtSpends = if specValid s then specInputs s else specCollateral s
        , builtCreates =
            if specValid s
                then zip [0 ..] (specOutputs s)
                else
                    [ (fromIntegral (length (specOutputs s)), r)
                    | Just r <- [specReturn s]
                    ]
        }
  where
    theBody =
        body
            ( [ (0, inputsItem (specForm s) (specInputs s))
              , (1, array (specOutputs s))
              , (2, uint (specSalt s))
              ]
                <> [(9, m) | Just m <- [specMint s]]
                <> [ (13, inputsItem AsSet (specCollateral s))
                   | not (null (specCollateral s))
                   ]
                <> [(16, r) | Just r <- [specReturn s]]
            )
    witnesses =
        mapOf
            [
                ( uint 0
                , array
                    [ array
                        [ byteString (BS.replicate 32 (fromIntegral (specSalt s)))
                        , byteString (BS.replicate 64 0x5a)
                        ]
                    ]
                )
            ]
    auxiliary
        | even (specSalt s) =
            Just
                ( AuxiliaryData
                    (mapOf [(uint 674, mapOf [(uint 1, byteString "note")])])
                )
        | otherwise = Nothing

inputsItem :: InputForm -> [TxInput] -> ByteString
inputsItem form ins = case form of
    AsArray -> array items
    AsSet -> tagged 258 (array items)
    AsIndefiniteArray -> arrayIndefinite items
    AsIndefiniteSet -> tagged 258 (arrayIndefinite items)
  where
    items = [input txid (uint index) | TxInput (TxId txid) index <- ins]

-- | The reference of the output of a built transaction at an index.
holderOf :: Built -> Word64 -> TxInput
holderOf b = TxInput (builtId b)

{- | A transaction that creates plain outputs, to fund others. Its own input is
a reference nothing supplies and nothing reads.
-}
funding :: Word64 -> Built
funding salt =
    build
        ( plain
            (1000 + salt)
            [TxInput (TxId (BS.replicate 32 0xee)) salt]
            [ legacyOutput
                (BS.replicate 29 0x62)
                (coinValue (uint (3000000 + salt)))
                []
            , legacyOutput
                (BS.replicate 29 0x63)
                (coinValue (uint (4000000 + salt)))
                []
            ]
        )

-- ---------------------------------------------------------------------
-- A chain

-- | The history of the token: the mint and then the moves.
data Chain = Chain
    { chainPath :: [Built]
    -- ^ the mint first
    , chainHolders :: [TxInput]
    -- ^ the token-holding output each transaction of the path created
    , chainFunding :: [Built]
    -- ^ the transactions that created the other inputs of the path
    }

{- | The token minted once and moved the given number of times. The moves
differ in the position of the token among their inputs and outputs, in the
form of both and in the funding they spend.
-}
chain :: Int -> Chain
chain moves =
    Chain
        { chainPath = path
        , chainHolders = holders
        , chainFunding = fundings
        }
  where
    fundingFor i =
        ( funding (fromIntegral (3 * i))
        , funding (fromIntegral (3 * i + 1))
        , funding (fromIntegral (3 * i + 2))
        )
    fundings =
        concat
            [[a, b, d] | i <- [0 .. moves + 1], let (a, b, d) = fundingFor i]
    (path, holders) = go 0 [] []
    go i builtSoFar heldSoFar
        | i > moves = (reverse builtSoFar, reverse heldSoFar)
        | otherwise =
            let (f0, f1, f2) = fundingFor i
                (r0, r0b, r1, r2) = (holderOf f0 0, holderOf f0 1, holderOf f1 1, holderOf f2 0)
                (g0, g1, g2) = fundingFor (i + 1)
                (n0, n0b, n1, n2) = (holderOf g0 0, holderOf g0 1, holderOf g1 1, holderOf g2 0)
                grand = case drop 1 builtSoFar of
                    g : _ -> [holderOf g 1]
                    [] -> []
                tokenIndex = fromIntegral (i `mod` 3) :: Word64
                outs =
                    [ if fromIntegral k == tokenIndex
                        then tokenOutput i
                        else decoy k
                    | k <- [0 .. 2 :: Int]
                    ]
                held = case heldSoFar of
                    [] -> []
                    h : _ -> [h]
                (ins, mint) = case (i, i `mod` 3) of
                    (0, _) -> ([r0, r0b], Just mintOfToken)
                    (_, 0) -> (r0 : held <> [r1], Nothing)
                    -- a step whose funding is the one the next step spends too, so
                    -- that expanding it reads no creator it has not read already
                    (_, 1) -> (held <> [n0, n0b, n1, n2], Nothing)
                    -- a step that also spends a non-token output of its
                    -- grandparent
                    _ -> ([r0, r1, r2] <> held <> grand, Nothing)
                form = [AsArray, AsSet, AsIndefiniteArray, AsIndefiniteSet] !! (i `mod` 4)
                b =
                    build
                        ((plain (fromIntegral i) ins outs){specForm = form, specMint = mint})
            in  go (i + 1) (b : builtSoFar) (holderOf b tokenIndex : heldSoFar)
    decoy k =
        legacyOutput
            (BS.replicate 29 0x64)
            (coinValue (uint (1000000 + fromIntegral k)))
            []

-- | What the walk of the chain is compared with: transactions and output bytes.
data Oracle = Oracle
    { oracleMaterial :: TxId -> Maybe TxMaterial
    , oracleOutput :: TxInput -> Maybe Output
    }

-- | The chain as an oracle: everything it built.
chainOracle :: Chain -> Oracle
chainOracle c = oracleOfBuilt (chainPath c <> chainFunding c)

-- | Some built transactions as an oracle.
oracleOfBuilt :: [Built] -> Oracle
oracleOfBuilt everything =
    Oracle
        { oracleMaterial = (`Map.lookup` materials)
        , oracleOutput = \(TxInput txid index) ->
            Output <$> (Map.lookup txid created >>= lookup index)
        }
  where
    materials = Map.fromList [(builtId b, builtMaterial b) | b <- everything]
    created = Map.fromList [(builtId b, builtCreates b) | b <- everything]

-- | The first input a transaction spends.
firstSpend :: Built -> TxInput
firstSpend b = case builtSpends b of
    i : _ -> i
    [] -> error "the transaction spends nothing"

-- | The mint of the chain.
chainMint :: Chain -> Built
chainMint c = case chainPath c of
    b : _ -> b
    [] -> error "the chain has no mint"

-- | The live output of the chain: its newest holder with its bytes.
liveOf :: Chain -> OutputEntry
liveOf c = case ( last (chainHolders c)
                , oracleOutput (chainOracle c) (last (chainHolders c))
                ) of
    (ref, Just o) -> OutputEntry ref o
    _ -> error "the chain has no live output"

-- ---------------------------------------------------------------------
-- A world and its provider

-- | What a provider holds and how it behaves.
data World = World
    { worldLedger :: Map TxId TxMaterial
    -- ^ the transactions it supplies
    , worldLive :: [OutputEntry]
    -- ^ what the outputs query by asset answers
    , worldLineage :: TxInput -> [TxId] -> LineageResult
    -- ^ what the lineage operation answers
    , worldProfile :: CapabilityProfile
    -- ^ what the provider declares
    , worldRefusing :: OperationName -> Maybe Refusal
    -- ^ the operations the provider refuses, with the refusal
    , worldLineageNth :: Maybe (Int -> TxInput -> LineageResult)
    {- ^ when given, what the lineage operation answers by the number of the
    call, from zero, and the output it starts from; it replaces
    'worldLineage'
    -}
    }

-- | A world of the chain: everything supplied, the newest holder live, no lineage.
world :: Chain -> World
world c =
    World
        { worldLedger = ledgerOf (chainPath c <> chainFunding c)
        , worldLive = [liveOf c]
        , worldLineage = \_ _ -> LineageNotFound
        , worldProfile = layerZeroProfile
        , worldRefusing = const Nothing
        , worldLineageNth = Nothing
        }

-- | The ledger of some transactions, by id.
ledgerOf :: [Built] -> Map TxId TxMaterial
ledgerOf bs = Map.fromList [(builtId b, builtMaterial b) | b <- bs]

-- | A provider over a world, counting what it is asked.
served :: World -> IO Memory
served w = do
    m <-
        memory
            Script
                { scriptProfile = worldProfile w
                , scriptRefuseProfile = Nothing
                , scriptRespond = respond
                }
    case worldLineageNth w of
        Nothing -> pure m
        Just answerFor -> do
            counter <- newIORef (0 :: Int)
            let viaMemory = providerLineage (memoryProvider m)
                numbered request = do
                    n <- atomicModifyIORef' counter (\k -> (k + 1, k))
                    fmap
                        (fmap (\a -> a{answerValue = answerFor n (lineageFrom request)}))
                        (viaMemory request)
            pure
                m{memoryProvider = (memoryProvider m){providerLineage = numbered}}
  where
    base = scriptRespond (serving (worldProfile w))
    replace request k = case base request of
        Left refusal -> Left refusal
        Right answer -> Right (k answer)
    respond request
        | Just refusal <- worldRefusing w (operationOf request) = Left refusal
        | otherwise = answered request
    answered request = case request of
        RequestOutputs r
            | QueryAsset _ <- outputsQuery r ->
                replace request $ \case
                    AnswerOutputs a -> AnswerOutputs a{answerValue = worldLive w}
                    other -> other
        RequestTransactions r ->
            replace request $ \case
                AnswerTransactions a ->
                    AnswerTransactions
                        a
                            { answerValue =
                                NE.map
                                    ( \i ->
                                        maybe
                                            TransactionNotFound
                                            TransactionFound
                                            (Map.lookup i (worldLedger w))
                                    )
                                    (transactionsTxIds r)
                            }
                other -> other
        RequestLineage r ->
            replace request $ \case
                AnswerLineage a ->
                    AnswerLineage
                        a{answerValue = worldLineage w (lineageFrom r) (lineageFrontier r)}
                other -> other
        _ -> base request

-- | Walk over a world: the answer and the requests the provider received.
walk
    :: Oracle
    -> World
    -> WalkStart
    -> [TxInput]
    -> IO (Either WalkRefusal WalkAnswer, [Request])
walk oracle w start checkpoints = do
    m <- served w
    answered <- walkResult m $ \reader ->
        walkUniqueToken reader asset start checkpoints
    received <- requestsReceived m
    -- every answer is held to the rules of every answer when the example ends
    either (const (pure ())) (owe oracle) answered
    pure (answered, received)

-- | Run a use of a reader of a provider that is not refused.
walkResult
    :: Memory -> (forall b ks. Reader ('Profile b ks) -> IO a) -> IO a
walkResult m use = do
    r <- withProvider needNothing (Network 1) (memoryProvider m) use
    either (\e -> fail ("no reader: " <> show e)) pure r

-- | What a provider was asked, by operation, in order.
data Reads = Reads
    { readOutputs :: [OutputQuery]
    , readBatches :: [[TxId]]
    , readLineages :: [(TxInput, [TxId])]
    , readOthers :: [Request]
    -- ^ every request that is none of these and is not the profile query
    }

-- | The requests received, sorted by what they asked.
readsOf :: [Request] -> Reads
readsOf requests =
    Reads
        { readOutputs = [outputsQuery r | RequestOutputs r <- requests]
        , readBatches =
            [NE.toList (transactionsTxIds r) | RequestTransactions r <- requests]
        , readLineages =
            [(lineageFrom r, lineageFrontier r) | RequestLineage r <- requests]
        , readOthers =
            [ r
            | r <- requests
            , case r of
                RequestOutputs _ -> False
                RequestTransactions _ -> False
                RequestLineage _ -> False
                RequestProfile _ -> False
                _ -> True
            ]
        }

-- ---------------------------------------------------------------------
-- What every answer satisfies

{- | What an answer of a walk must satisfy, whatever the case: the steps link
by full reference from created to spent, oldest first; the material and the
bytes of every output are those of the oracle; the first step is the mint
exactly when nothing was met. A violation is a line of text.
-}
violations :: Oracle -> WalkAnswer -> [String]
violations oracle (WalkAnswer end steps) =
    concat (zipWith stepViolations [0 :: Int ..] steps)
        <> concat (zipWith linkViolations steps (drop 1 steps))
        <> endViolations
  where
    stepViolations n s =
        [ "step " <> show n <> ": material is not the received one"
        | oracleMaterial oracle (stepTransaction s) /= Just (stepMaterial s)
        ]
            <> [ "step " <> show n <> ": the transaction is not the hash of its body"
               | materialId (stepMaterial s) /= stepTransaction s
               ]
            <> concatMap
                (entryViolations n)
                (catMaybes [stepSpent s, stepCreated s])
            <> [ "step " <> show n <> ": the created output is not created by the step"
               | Just e <- [stepCreated s]
               , inputTxId (entryInput e) /= stepTransaction s
               ]
            <> [ "step " <> show n <> ": the spent output is created by the step"
               | Just e <- [stepSpent s]
               , inputTxId (entryInput e) == stepTransaction s
               ]
    entryViolations n e =
        [ "step "
            <> show n
            <> ": output "
            <> show (entryInput e)
            <> " is not the bytes of the oracle"
        | oracleOutput oracle (entryInput e) /= Just (entryOutput e)
        ]
    linkViolations a b =
        [ "the output created by "
            <> show (stepTransaction a)
            <> " is not the output spent by "
            <> show (stepTransaction b)
        | stepCreated a /= stepSpent b || isNothing (stepCreated a)
        ]
    endViolations = case (end, steps) of
        (NoIntersection, []) -> ["no intersection and no step"]
        (NoIntersection, s : _) ->
            [ "no intersection, and the first step spends an output"
            | isJust (stepSpent s)
            ]
        (Intersection _, []) -> []
        (Intersection c, s : _) ->
            [ "the first step does not spend the checkpoint " <> show c
            | fmap entryInput (stepSpent s) /= Just c
            ]

-- | The id of a transaction: the hash of its body.
materialId :: TxMaterial -> TxId
materialId m = case txBody m of
    TransactionBody b -> bodyId b

-- | The id a body hashes to.
bodyId :: ByteString -> TxId
bodyId b = TxId (BA.convert (hash b :: Digest Blake2b_256))

{- | The answers of the walks of the example that is running, with the oracle
each is held to. An answer is held to the rules of 'violations' after the
example has said what it came to say: a case fails for its own reason first,
and for the rules of every answer only when it had none.
-}
owed :: IORef [(Oracle, WalkAnswer)]
owed = unsafePerformIO (newIORef [])
{-# NOINLINE owed #-}

-- | Hold an answer to the rules of 'violations' when the example ends.
owe :: Oracle -> WalkAnswer -> IO ()
owe oracle answer = atomicModifyIORef' owed (\xs -> ((oracle, answer) : xs, ()))

-- | Forget what the example owed.
forgetOwed :: IO ()
forgetOwed = writeIORef owed []

-- | Fail when an answer of the example breaks any of the rules of 'violations'.
checkOwed :: Expectation
checkOwed = do
    pending <- readIORef owed
    let found = concat [violations oracle answer | (oracle, answer) <- pending]
    unless (null found) (expectationFailure (unlines found))

{- | A provider that notes every request it receives, at the boundary the
reader reads through: what the walk asks, and nothing of what a backend
does below that to serve it.
-}
tracing :: Provider -> IO (Provider, IO [Request])
tracing provider = do
    seen <- newIORef []
    let note wrap call request = do
            atomicModifyIORef' seen (\xs -> (wrap request : xs, ()))
            call request
    pure
        ( provider
            { providerOutputs = note RequestOutputs (providerOutputs provider)
            , providerProtocolParameters =
                note RequestProtocolParameters (providerProtocolParameters provider)
            , providerNetworkTime =
                note RequestNetworkTime (providerNetworkTime provider)
            , providerScriptRegistered =
                note RequestScriptRegistered (providerScriptRegistered provider)
            , providerMintRecord =
                note RequestMintRecord (providerMintRecord provider)
            , providerHistory = note RequestHistory (providerHistory provider)
            , providerInclusion =
                note RequestInclusion (providerInclusion provider)
            , providerTransactions =
                note RequestTransactions (providerTransactions provider)
            , providerLineage = note RequestLineage (providerLineage provider)
            , providerTip = note RequestTip (providerTip provider)
            , providerServedNetwork =
                note RequestServedNetwork (providerServedNetwork provider)
            , providerPoints = note RequestPoints (providerPoints provider)
            }
        , reverse <$> readIORef seen
        )

-- | The output of a chain's token holder, with its bytes as written.
entryOf :: Chain -> Int -> OutputEntry
entryOf c n = case (drop n (chainHolders c), chainOracle c) of
    (ref : _, oracle) | Just o <- oracleOutput oracle ref -> OutputEntry ref o
    _ -> error "the chain has no such holder"

-- | What a walk asked of the reader, in the order it asked.
data Asked
    = -- | a lineage read: the output it starts from and the frontier given
      AskedLineage TxInput [TxId]
    | -- | a transactions read: the ids asked
      AskedTransactions [TxId]
    deriving stock (Eq, Show)

-- | The lineage and transactions reads among the requests, in order.
askedOf :: [Request] -> [Asked]
askedOf requests =
    [ case r of
        RequestLineage l -> AskedLineage (lineageFrom l) (lineageFrontier l)
        RequestTransactions t -> AskedTransactions (NE.toList (transactionsTxIds t))
        _ -> error "askedOf: a request that is neither"
    | r <- requests
    , case r of
        RequestLineage _ -> True
        RequestTransactions _ -> True
        _ -> False
    ]
