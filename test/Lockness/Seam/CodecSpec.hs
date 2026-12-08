module Lockness.Seam.CodecSpec (spec) where

import Codec.CBOR.Decoding
    ( Decoder
    , decodeListLen
    , decodeMapLen
    , decodeWithByteSpan
    , decodeWord
    )
import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm)
import Control.Exception (finally)
import Control.Monad (replicateM, void)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Either (fromLeft)
import Data.Foldable (for_)
import Data.List (isInfixOf, sort)
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Lockness.Seam.Codec
    ( AnyObject (..)
    , Codec
    , DecodeError (..)
    , Received
    , decode
    , decodeByRule
    , encodeAny
    , outputsAnswerCodec
    , receivedValue
    , reemit
    , ruleNames
    , transactionsAnswerCodec
    )
import Lockness.Seam.Corpus
import Lockness.Seam.Objects
    ( OperationAnswer (..)
    , Output (..)
    , OutputEntry (..)
    , TransactionBody (..)
    , TxInput (..)
    , TxMaterial (..)
    )
import Lockness.Seam.Rewrite (bignumForms, rewrite, taggedForms)
import System.Directory
    ( createDirectory
    , createDirectoryIfMissing
    , getTemporaryDirectory
    , removePathForcibly
    )
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec
    ( Spec
    , describe
    , expectationFailure
    , it
    , runIO
    , shouldBe
    , shouldContain
    , shouldNotBe
    , shouldSatisfy
    )
import Test.Hspec.QuickCheck (modifyMaxSuccess)
import Test.QuickCheck
    ( Gen
    , arbitrary
    , counterexample
    , forAll
    , generate
    , property
    , (===)
    )

spec :: Spec
spec = describe "Lockness.Seam.Codec" $ do
    loaded <- runIO loadCorpus
    describe "corpus" $ do
        describe "round trip" (withCorpus loaded roundTrip)
        describe "coverage" (coverage loaded)
        describe "negative" (withCorpus loaded negative)
    describe "ledger bytes" (withCorpus loaded ledgerBytes)
    describe "uncovered branches" (withCorpus loaded uncoveredBranches)

-- | A group that needs the corpus fails, as a test, when there is none.
withCorpus :: Either String Corpus -> (Corpus -> Spec) -> Spec
withCorpus (Left err) _ =
    it "the corpus is available" $
        expectationFailure err
withCorpus (Right corpus) k = k corpus

-- ---------------------------------------------------------------------
-- Decoding an example under its rule

bytesOf :: Corpus -> FilePath -> Either String ByteString
bytesOf corpus path =
    maybe
        (Left ("no bytes for " <> path))
        Right
        (exampleBytes corpus path)

decodeUnder :: Text -> ByteString -> Either String AnyObject
decodeUnder rule bytes = case decodeByRule rule of
    Nothing -> Left ("no decoder for the rule " <> T.unpack rule)
    Just decoder -> either (Left . failure) Right (decoder bytes)
  where
    failure (DecodeError why) = T.unpack why

accepted :: Text -> ByteString -> Bool
accepted rule = either (const False) (const True) . decodeUnder rule

decodeExample :: Corpus -> Example -> Either String AnyObject
decodeExample corpus e =
    bytesOf corpus (examplePath e) >>= decodeUnder (exampleRule e)

-- ---------------------------------------------------------------------
-- Row corpus-round-trip

roundTrip :: Corpus -> Spec
roundTrip corpus = do
    it "the corpus has valid examples" $
        null (valid corpus) `shouldBe` False
    for_ (valid corpus) $ \e ->
        it (examplePath e <> " as " <> T.unpack (exampleRule e)) $ do
            bytes <- orFail (bytesOf corpus (examplePath e))
            object <- orFail (decodeUnder (exampleRule e) bytes)
            case object of
                AnyObject _ received -> reemit received `shouldBe` bytes
            encodeAny object `shouldBe` bytes

orFail :: Either String a -> IO a
orFail = either (\err -> expectationFailure err >> fail err) pure

-- ---------------------------------------------------------------------
-- Row corpus-covered

coverage :: Either String Corpus -> Spec
coverage loaded = do
    it "the corpus variable names a directory with a manifest" $
        either expectationFailure (const (pure ())) loaded
    withCorpus loaded $ \corpus -> do
        let manifest = corpusManifest corpus
        it "manifest, directory and decoders agree" $
            corpusProblems manifest (corpusFiles corpus) ruleNames
                `shouldBe` []
        it "every top-level rule has a decoder" $
            for_ (manifestTopLevelRules manifest) $ \rule ->
                (rule, rule `elem` ruleNames) `shouldBe` (rule, True)
        for_ ["request", "answer", "refusal"] $ \union ->
            it
                ("every alternative of " <> T.unpack union <> " has a valid example")
                $ do
                    let alternatives = unionAlternatives (corpusCddl corpus) union
                        defined = definedRules (corpusCddl corpus)
                        expected = case union of
                            "request" ->
                                "acquisition"
                                    : filter ("-request" `T.isSuffixOf`) defined
                            "answer" ->
                                filter ("-answer" `T.isSuffixOf`) defined
                            _ -> filter ("-refusal" `T.isSuffixOf`) defined
                    alternatives `shouldNotBe` []
                    sort alternatives `shouldBe` sort expected
                    for_ alternatives $ \rule ->
                        (rule, any ((== rule) . exampleRule) (valid corpus))
                            `shouldBe` (rule, True)
        describe
            "the verdict through the union equals the verdict of the rule"
            $ for_ (manifestExamples manifest)
            $ \e ->
                for_ (unionOf (exampleRule e)) $ \union ->
                    it (examplePath e <> " as " <> T.unpack union) $ do
                        bytes <- orFail (bytesOf corpus (examplePath e))
                        case exampleVerdict e of
                            Accept -> do
                                object <- orFail (decodeUnder union bytes)
                                case object of
                                    AnyObject _ received ->
                                        reemit received `shouldBe` bytes
                            Reject -> accepted union bytes `shouldBe` False
    describe "the check can fail" $ do
        let manifest =
                Manifest
                    { manifestExamples =
                        [ Example "valid/a.cbor" "tip-answer" Accept Nothing
                        , Example "invalid/b.cbor" "tip-answer" Reject (Just "valid/a.cbor")
                        ]
                    , manifestTopLevelRules = ["answer"]
                    , manifestSlices = []
                    }
            files =
                [ "valid/a.cbor"
                , "valid/a.diag"
                , "invalid/b.cbor"
                , "invalid/b.diag"
                ]
            rules = ["tip-answer", "answer"]
            problems = corpusProblems manifest
        it "accepts a consistent corpus" $
            problems files rules `shouldBe` []
        it "refuses an unset variable" $ do
            result <- loadCorpusFrom Nothing
            refusal result `shouldContain` corpusVariable
        it "refuses a missing directory" $ do
            result <- loadCorpusFrom (Just "/nonexistent/lockness/corpus")
            refusal result `shouldContain` "is not a directory"
        it "refuses an empty directory" $
            withTemporaryDirectory "empty" $ \dir -> do
                result <- loadCorpusFrom (Just dir)
                refusal result `shouldContain` "manifest.json"
        it "reports a directory without examples" $
            problems [] rules `shouldSatisfy` mentions "no example file"
        it "reports an example file the manifest does not list" $
            problems ("valid/c.cbor" : "valid/c.diag" : files) rules
                `shouldSatisfy` mentions "valid/c.cbor"
        it "reports a manifest entry without a file" $
            problems (filter (/= "valid/a.cbor") files) rules
                `shouldSatisfy` mentions "valid/a.cbor"
        it "reports a binary without its rendering" $
            problems (filter (/= "valid/a.diag") files) rules
                `shouldSatisfy` mentions "valid/a.cbor"
        it "reports a rule without a decoder" $
            problems files ["answer"] `shouldSatisfy` mentions "tip-answer"
        it "reports a manifest that lists nothing" $
            corpusProblems (manifest{manifestExamples = []}) files rules
                `shouldSatisfy` mentions "lists no example"
        it "reads every alternative of a union, the first on its own line" $
            unionAlternatives
                "answer =\n    one-answer\n  / two-answer ; two\n  / three-answer\n\nother = 1\n"
                "answer"
                `shouldBe` ["one-answer", "two-answer", "three-answer"]
        it "reads the alternatives of a union written on one line" $
            unionAlternatives
                "answer = one-answer / two-answer\n\nx = 1\n"
                "answer"
                `shouldBe` ["one-answer", "two-answer"]
        it "reports a file outside valid and invalid" $
            problems ("orphan.cbor" : "orphan.diag" : files) rules
                `shouldSatisfy` mentions "orphan.cbor"
        it "reports a file that is neither binary nor rendering" $
            problems ("valid/notes.txt" : files) rules
                `shouldSatisfy` mentions "valid/notes.txt"
        describe "a corpus directory with a file added"
            $ for_
                ["orphan.cbor", "extra/orphan.cbor", "valid/orphan.txt", "notes.txt"]
            $ \added ->
                it ("reports " <> added) $ do
                    real <- lookupEnv corpusVariable
                    source <-
                        maybe
                            ( expectationFailure (corpusVariable <> " is not set")
                                >> fail "no corpus"
                            )
                            pure
                            real
                    withTemporaryDirectory "damaged" $ \copy -> do
                        copyTree source copy
                        createDirectoryIfMissing
                            True
                            (takeDirectory (copy </> "examples" </> added))
                        BS.writeFile (copy </> "examples" </> added) (BS.pack [0xf6])
                        result <- loadCorpusFrom (Just copy)
                        case result of
                            Left err ->
                                expectationFailure ("the damaged corpus did not load: " <> err)
                            Right damaged ->
                                corpusProblems
                                    (corpusManifest damaged)
                                    (corpusFiles damaged)
                                    ruleNames
                                    `shouldSatisfy` mentions added

-- | The refusal of a load that must fail; a load that succeeds is an error.
refusal :: Either String a -> String
refusal = fromLeft "the corpus loaded"

-- | Some problem names the given path or phrase.
mentions :: String -> [String] -> Bool
mentions needle = any (needle `isInfixOf`)

{- | Run an action in a directory created for it, with a name no other run
shares. The directory is created here (creation fails if the path exists),
so what is removed afterwards is only what this call made.
-}
withTemporaryDirectory :: String -> (FilePath -> IO a) -> IO a
withTemporaryDirectory label action = do
    tmp <- getTemporaryDirectory
    unique <- generate (arbitrary :: Gen Word64)
    let dir = tmp </> ("lockness-" <> label <> "-" <> show unique)
    createDirectory dir
    action dir `finally` removePathForcibly dir

-- ---------------------------------------------------------------------
-- Row negatives-rejected

negative :: Corpus -> Spec
negative corpus = do
    it "the corpus has invalid examples" $
        null (invalid corpus) `shouldBe` False
    for_ (invalid corpus) $ \e ->
        it (examplePath e <> " under " <> T.unpack (exampleRule e)) $ do
            base <- case exampleBase e of
                Nothing -> expectationFailure "no base" >> fail "no base"
                Just b -> pure b
            baseExample <- orFail (find' base)
            _ <- orFail (decodeExample corpus baseExample)
            bytes <- orFail (bytesOf corpus (examplePath e))
            accepted (exampleRule e) bytes `shouldBe` False
    describe "beyond the CDDL" $ do
        for_ beyondCddl $ \(name, basePath, edit) ->
            it name $ do
                baseExample <- orFail (find' basePath)
                _ <- orFail (decodeExample corpus baseExample)
                bytes <- orFail (bytesOf corpus basePath)
                term <- orFail (readTerm bytes)
                edited <- writeTerm <$> orFail (edit term)
                edited `shouldNotBe` bytes
                accepted (exampleRule baseExample) edited `shouldBe` False
        it "bytes after the object are rejected" $ do
            baseExample <- orFail (find' "valid/answer-tip.cbor")
            bytes <- orFail (bytesOf corpus (examplePath baseExample))
            _ <- orFail (decodeExample corpus baseExample)
            accepted (exampleRule baseExample) (bytes <> BS.singleton 0)
                `shouldBe` False
    describe "forms the CDDL types cannot produce" $ do
        it "the corpus has integers to write as bignums" $
            all (null . bignumForms) (examplesTerms corpus)
                `shouldBe` False
        for_ (valid corpus) $ \e ->
            it (examplePath e) $ do
                bytes <- orFail (bytesOf corpus (examplePath e))
                _ <- orFail (decodeUnder (exampleRule e) bytes)
                term <- orFail (readTerm bytes)
                let variants = map writeTerm (bignumForms term <> taggedForms term)
                filter (accepted (exampleRule e)) variants `shouldBe` []
  where
    examplesTerms c =
        [ term
        | e <- valid c
        , Right bytes <- [bytesOf c (examplePath e)]
        , Right term <- [readTerm bytes]
        ]
    find' path = case filter
        ((== path) . examplePath)
        (manifestExamples (corpusManifest corpus)) of
        (e : _) -> Right e
        [] -> Left ("no example " <> path)

profileTerm :: Bool -> Term
profileTerm binds =
    TMap
        [ (TString "version", TInt 1)
        , (TString "binds-points", TBool binds)
        , (TString "evidence", TList [])
        , (TString "walks-lineage", TBool False)
        ]

ratioTerm :: Int -> Int -> Term
ratioTerm n d =
    TMap [(TString "numerator", TInt n), (TString "denominator", TInt d)]

duplicateFirstKey :: Term -> Either String Term
duplicateFirstKey (TMap (p : ps)) = Right (TMap (p : p : ps))
duplicateFirstKey _ = Left "not a map"

duplicateFirstItem :: Term -> Term
duplicateFirstItem (TList (x : xs)) = TList (x : x : xs)
duplicateFirstItem t = t

-- | Rejections the README lists as beyond what the CDDL says.
beyondCddl :: [(String, FilePath, Term -> Either String Term)]
beyondCddl =
    [
        ( "a bound session whose profile binds no points"
        , "valid/session-bound.cbor"
        , editAt ["profile"] (const (profileTerm False))
        )
    ,
        ( "an unbound session whose profile binds points"
        , "valid/session-bound.cbor"
        , editAt ["binding"] (const (TList [TString "unbound"]))
        )
    ,
        ( "an evidence kind listed twice in a profile"
        , "valid/session-bound.cbor"
        , editAt ["profile", "evidence"] duplicateFirstItem
        )
    ,
        ( "an expansion rate above one"
        , "valid/answer-protocol-parameters.cbor"
        , editAt ["value", "expansion-rate"] (const (ratioTerm 3 2))
        )
    ,
        ( "a pool voting threshold above one"
        , "valid/answer-protocol-parameters.cbor"
        , editAt
            ["value", "pool-voting-thresholds", "committee-normal"]
            (const (ratioTerm 5 4))
        )
    ,
        ( "a drep voting threshold above one"
        , "valid/answer-protocol-parameters.cbor"
        , editAt
            ["value", "drep-voting-thresholds", "treasury-withdrawal"]
            (const (ratioTerm 2 1))
        )
    ,
        ( "a zero denominator in the pledge influence"
        , "valid/answer-protocol-parameters.cbor"
        , editAt
            ["value", "pool-pledge-influence", "denominator"]
            (const (TInt 0))
        )
    ,
        ( "a zero denominator in an execution price"
        , "valid/answer-protocol-parameters.cbor"
        , editAt
            ["value", "execution-prices", "mem", "denominator"]
            (const (TInt 0))
        )
    ,
        ( "a map with a key twice"
        , "valid/request-tip.cbor"
        , duplicateFirstKey
        )
    ]

-- ---------------------------------------------------------------------
-- Row ledger-bytes-as-received

ledgerBytes :: Corpus -> Spec
ledgerBytes corpus = do
    describe "an output is a slice of the transaction body" $ do
        it "the manifest lists slices" $
            null (manifestSlices (corpusManifest corpus)) `shouldBe` False
        for_ (manifestSlices (corpusManifest corpus)) $ \s ->
            it (sliceExample s <> " entry " <> show (sliceEntry s)) $ do
                outputsBytes <- orFail (bytesOf corpus (sliceExample s))
                transactionsBytes <- orFail (bytesOf corpus (sliceOf s))
                outputs <- orFail (decodeTyped outputsAnswerCodec outputsBytes)
                transactions <-
                    orFail (decodeTyped transactionsAnswerCodec transactionsBytes)
                OutputEntry{entryInput, entryOutput} <-
                    orFail (at (sliceEntry s) (answerValue (receivedValue outputs)))
                TxMaterial{txBody = TransactionBody body} <-
                    orFail
                        ( at
                            (sliceTransaction s)
                            (NE.toList (answerValue (receivedValue transactions)))
                        )
                slices <- orFail (outputSlices body)
                slice <- orFail (at (sliceOutput s) slices)
                entryOutput `shouldBe` Output slice
                inputIndex entryInput `shouldBe` fromIntegral (sliceOutput s)
    describe "another valid form of an example" $
        modifyMaxSuccess (const 25) $
            for_ (valid corpus) $ \e ->
                it (examplePath e) $
                    case prepare e of
                        Left err -> counterexample err (property False)
                        Right (original, term) ->
                            forAll (rewrite term) $ \alternative ->
                                case decodeUnder (exampleRule e) alternative of
                                    Left err -> counterexample err (property False)
                                    Right object ->
                                        property
                                            ( (reemit' object, encodeAny object)
                                                === (alternative, encodeAny original)
                                            )
    describe "the rewritten forms are not the examples" $
        for_ (valid corpus) $ \e ->
            it (examplePath e) $ do
                bytes <- orFail (bytesOf corpus (examplePath e))
                term <- orFail (readTerm bytes)
                forms <- generate (replicateM 20 (rewrite term))
                any (/= bytes) forms `shouldBe` True
  where
    reemit' (AnyObject _ received) = reemit received
    prepare e = do
        bytes <- bytesOf corpus (examplePath e)
        original <- decodeUnder (exampleRule e) bytes
        term <- readTerm bytes
        pure (original, term)

decodeTyped :: Codec a -> ByteString -> Either String (Received a)
decodeTyped codec bytes =
    either
        (\(DecodeError why) -> Left (T.unpack why))
        Right
        (decode codec bytes)

at :: Int -> [a] -> Either String a
at i xs = case drop i xs of
    (x : _) | i >= 0 -> Right x
    _ -> Left ("no item " <> show i)

{- | The bytes of each output of a transaction body, as they stand in the
body: the elements of the array under key 1 of the body's map.
-}
outputSlices :: ByteString -> Either String [ByteString]
outputSlices body =
    case deserialiseFromBytes bodyDecoder (LBS.fromStrict body) of
        Left err -> Left (show err)
        Right (_, spans) ->
            Right
                [BS.take (end - start) (BS.drop start body) | (start, end) <- spans]
  where
    bodyDecoder :: Decoder s [(Int, Int)]
    bodyDecoder = do
        entries <- decodeMapLen
        go entries []
    go :: Int -> [(Int, Int)] -> Decoder s [(Int, Int)]
    go 0 found = pure found
    go n found = do
        key <- decodeWord
        if key == 1
            then do
                len <- decodeListLen
                spans <- replicateM len $ do
                    ((), start, end) <- decodeWithByteSpan (void decodeTerm)
                    pure (fromIntegral start, fromIntegral end)
                go (n - 1) spans
            else decodeTerm >> go (n - 1) found

-- ---------------------------------------------------------------------
-- Branches of the CDDL that the pinned corpus has no example for

{- | The corpus has no session whose profile lists a later evidence kind and
no outputs answer whose witness holds an asset evidence kind. These cases
are built from examples of the corpus with the one part changed that the
CDDL allows, and each has a minimal variant the CDDL forbids.
-}
uncoveredBranches :: Corpus -> Spec
uncoveredBranches corpus = do
    describe "valid" $
        for_ validBranches $ \(name, base, edit) ->
            it name $ do
                (rule, bytes) <- variant corpus base edit
                object <- orFail (decodeUnder rule bytes)
                case object of
                    AnyObject _ received -> reemit received `shouldBe` bytes
                encodeAny object `shouldBe` bytes
    describe "invalid" $
        for_ invalidBranches $ \(name, base, edit) ->
            it name $ do
                (rule, bytes) <- variant corpus base edit
                accepted rule bytes `shouldBe` False

-- | An example of the corpus with one edit, its rule and its new bytes.
variant
    :: Corpus
    -> FilePath
    -> (Term -> Either String Term)
    -> IO (Text, ByteString)
variant corpus base edit = do
    example <- case filter
        ((== base) . examplePath)
        (manifestExamples (corpusManifest corpus)) of
        (e : _) -> pure e
        [] -> expectationFailure ("no example " <> base) >> fail base
    bytes <- orFail (bytesOf corpus base)
    _ <- orFail (decodeUnder (exampleRule example) bytes)
    edited <- writeTerm <$> orFail (readTerm bytes >>= edit)
    edited `shouldNotBe` bytes
    pure (exampleRule example, edited)

evidenceList :: [Text] -> Term -> Either String Term
evidenceList kinds = editAt ["profile", "evidence"] (const (TList (map TString kinds)))

witnessKind :: Text -> Term -> Either String Term
witnessKind kind = editAt ["witness"] $ \case
    TList (TMap pairs : rest) ->
        TList
            ( TMap
                [ (k, if k == TString "kind" then TString kind else v) | (k, v) <- pairs
                ]
                : rest
            )
    other -> other

validBranches :: [(String, FilePath, Term -> Either String Term)]
validBranches =
    [
        ( "a profile that lists the later kinds"
        , "valid/session-bound.cbor"
        , evidenceList ["protocol-parameters", "era-history"]
        )
    ,
        ( "a profile that lists every kind"
        , "valid/session-bound.cbor"
        , evidenceList
            [ "address-membership"
            , "address-completeness"
            , "asset-membership"
            , "asset-completeness"
            , "protocol-parameters"
            , "era-history"
            ]
        )
    ,
        ( "an outputs witness of asset membership"
        , "valid/answer-outputs-bound-witness.cbor"
        , witnessKind "asset-membership"
        )
    ,
        ( "an outputs witness of asset completeness"
        , "valid/answer-outputs-bound-witness.cbor"
        , witnessKind "asset-completeness"
        )
    ]

invalidBranches :: [(String, FilePath, Term -> Either String Term)]
invalidBranches =
    [
        ( "a later kind listed twice"
        , "valid/session-bound.cbor"
        , evidenceList ["protocol-parameters", "protocol-parameters"]
        )
    ,
        ( "a later kind in a profile that binds no points"
        , "valid/session-layer-zero.cbor"
        , evidenceList ["era-history"]
        )
    ,
        ( "an outputs witness of protocol parameters"
        , "valid/answer-outputs-bound-witness.cbor"
        , witnessKind "protocol-parameters"
        )
    ,
        ( "an outputs witness of the era history"
        , "valid/answer-outputs-bound-witness.cbor"
        , witnessKind "era-history"
        )
    ,
        ( "an outputs witness of an unknown asset kind"
        , "valid/answer-outputs-bound-witness.cbor"
        , witnessKind "asset-nonsense"
        )
    ]
