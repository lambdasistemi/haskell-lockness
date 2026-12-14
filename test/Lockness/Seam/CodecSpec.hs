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
import Data.List (isInfixOf, sort, stripPrefix)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import Lockness.Seam.Codec
    ( AnyObject (..)
    , Codec
    , DecodeError (..)
    , Received
    , answerCodec
    , decode
    , decodeByRule
    , encode
    , encodeAny
    , outputsAnswerCodec
    , receivedValue
    , reemit
    , refusalCodec
    , requestCodec
    , ruleNames
    , transactionsAnswerCodec
    )
import Lockness.Seam.Corpus
import Lockness.Seam.Memory (Fixtures (..), fixtures, requestFor)
import Lockness.Seam.Objects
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
    ( Expectation
    , Spec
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
    describe "version two" versionTwo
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

{- | A rejection case fails for the reason it names and for no other: the
bytes are refused, and the decoder's reason holds the words given. A decoder
that refused them for another reason (a payload that is wrong in itself, say)
does not satisfy it.
-}
rejectedFor :: Text -> ByteString -> String -> Expectation
rejectedFor rule bytes reason = case decodeUnder rule bytes of
    Right _ -> expectationFailure "the decoder accepted the bytes"
    Left why
        | reason `isInfixOf` why -> pure ()
        | otherwise ->
            expectationFailure
                ("rejected for another reason than " <> show reason <> ": " <> why)

-- | A rejection of the corpus-derived cases: one edit of an example and the reason.
data Rejection = Rejection
    { rejectionName :: String
    -- ^ what the case says
    , rejectionBase :: FilePath
    -- ^ the example it edits, by path or by @rule:name@
    , rejectionEdit :: Term -> Either String Term
    -- ^ the one edit
    , rejectionReason :: String
    -- ^ words the decoder's reason must hold
    }

{- | The path of the example a base names: the path itself, or, for
@rule:name@, the first valid example of that rule. The corpus decides which
example it is; the checks that edit it do not depend on its contents, only on
the rule it is an example of.
-}
resolveBase :: Corpus -> FilePath -> FilePath
resolveBase corpus base = case stripPrefix "rule:" base of
    Nothing -> base
    Just rule -> case filter ((== T.pack rule) . exampleRule) (valid corpus) of
        (e : _) -> examplePath e
        [] -> "no valid example of the rule " <> rule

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
                                filter ("-request" `T.isSuffixOf`) defined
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
        for_ beyondCddl $ \rejection ->
            it (rejectionName rejection) $ do
                (rule, bytes) <-
                    variant corpus (rejectionBase rejection) (rejectionEdit rejection)
                rejectedFor rule bytes (rejectionReason rejection)
        it "bytes after the object are rejected, for that reason" $ do
            baseExample <- orFail (find' (resolveBase corpus "rule:tip-answer"))
            bytes <- orFail (bytesOf corpus (examplePath baseExample))
            _ <- orFail (decodeExample corpus baseExample)
            rejectedFor
                (exampleRule baseExample)
                (bytes <> BS.singleton 0)
                "bytes after the object"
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

profileTerm :: Bool -> [Text] -> Term
profileTerm binds kinds =
    -- keys in the canonical order, so that the term is the encoder's own form
    TMap
        [ (TString "version", TInt 2)
        , (TString "evidence", TList (map TString kinds))
        , (TString "binds-points", TBool binds)
        , (TString "walks-lineage", TBool False)
        ]

ratioTerm :: Int -> Int -> Term
ratioTerm n d =
    TMap [(TString "numerator", TInt n), (TString "denominator", TInt d)]

duplicateFirstKey :: Term -> Either String Term
duplicateFirstKey (TMap (p : ps)) = Right (TMap (p : p : ps))
duplicateFirstKey _ = Left "not a map"

-- | Rejections the README lists as beyond what the CDDL says.
beyondCddl :: [Rejection]
beyondCddl =
    [ Rejection
        "a profile that binds no points and lists an evidence kind"
        "rule:profile-answer"
        (editAt ["value"] (const (profileTerm False ["address-membership"])))
        "binds no points"
    , Rejection
        "an evidence kind listed twice in a profile"
        "rule:profile-answer"
        ( editAt
            ["value"]
            (const (profileTerm True ["address-membership", "address-membership"]))
        )
        "listed twice"
    , Rejection
        "a profile of the first version of the format"
        "rule:profile-answer"
        (editAt ["value", "version"] (const (TInt 1)))
        "version"
    , Rejection
        "an expansion rate above one"
        "rule:protocol-parameters-answer"
        (editAt ["value", "expansion-rate"] (const (ratioTerm 3 2)))
        "a unit interval above one"
    , Rejection
        "a pool voting threshold above one"
        "rule:protocol-parameters-answer"
        ( editAt
            ["value", "pool-voting-thresholds", "committee-normal"]
            (const (ratioTerm 5 4))
        )
        "a unit interval above one"
    , Rejection
        "a drep voting threshold above one"
        "rule:protocol-parameters-answer"
        ( editAt
            ["value", "drep-voting-thresholds", "treasury-withdrawal"]
            (const (ratioTerm 2 1))
        )
        "a unit interval above one"
    , Rejection
        "a zero denominator in the pledge influence"
        "rule:protocol-parameters-answer"
        ( editAt
            ["value", "pool-pledge-influence", "denominator"]
            (const (TInt 0))
        )
        "outside 1.."
    , Rejection
        "a zero denominator in an execution price"
        "rule:protocol-parameters-answer"
        ( editAt
            ["value", "execution-prices", "mem", "denominator"]
            (const (TInt 0))
        )
        "outside 1.."
    , Rejection
        "a map with a key twice"
        "rule:tip-request"
        duplicateFirstKey
        "given twice"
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
                found <-
                    orFail
                        ( at
                            (sliceTransaction s)
                            (NE.toList (answerValue (receivedValue transactions)))
                        )
                TxMaterial{txBody = TransactionBody body} <- case found of
                    TransactionFound material -> pure material
                    TransactionNotFound ->
                        expectationFailure "the transaction is not found" >> fail "not found"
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

{- | The corpus has a profile that lists every evidence kind and an
outputs answer whose witness holds both asset evidence kinds, but none whose
profile lists only the later kinds. That case is built from an example of
the corpus with the one part changed that the CDDL allows, and each case
here has a minimal variant the CDDL forbids.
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
        for_ invalidBranches $ \rejection ->
            it (rejectionName rejection) $ do
                (rule, bytes) <-
                    variant corpus (rejectionBase rejection) (rejectionEdit rejection)
                rejectedFor rule bytes (rejectionReason rejection)

-- | An example of the corpus with one edit, its rule and its new bytes.
variant
    :: Corpus
    -> FilePath
    -> (Term -> Either String Term)
    -> IO (Text, ByteString)
variant corpus base edit = do
    example <- case filter
        ((== resolveBase corpus base) . examplePath)
        (manifestExamples (corpusManifest corpus)) of
        (e : _) -> pure e
        [] -> expectationFailure ("no example " <> base) >> fail base
    bytes <- orFail (bytesOf corpus (examplePath example))
    _ <- orFail (decodeUnder (exampleRule example) bytes)
    edited <- writeTerm <$> orFail (readTerm bytes >>= edit)
    edited `shouldNotBe` bytes
    pure (exampleRule example, edited)

evidenceList :: Bool -> [Text] -> Term -> Either String Term
evidenceList binds kinds = editAt ["value"] (const (profileTerm binds kinds))

{- | The answer with a witness of one evidence object of the given kind,
whatever witness it had.
-}
witnessKind :: Text -> Term -> Either String Term
witnessKind kind = \case
    TMap pairs ->
        Right
            ( TMap
                ( [(k, v) | (k, v) <- pairs, k /= TString "witness"]
                    <> [(TString "witness", TList [evidence])]
                )
            )
    _ -> Left "not a map"
  where
    evidence =
        TMap
            [ (TString "kind", TString kind)
            , (TString "partner-root", TBytes (BS.replicate 32 0))
            , (TString "proof", TBytes (BS.pack [1]))
            ]

validBranches :: [(String, FilePath, Term -> Either String Term)]
validBranches =
    [
        ( "a profile that lists the later kinds"
        , "rule:profile-answer"
        , evidenceList True ["protocol-parameters", "era-history"]
        )
    ]

invalidBranches :: [Rejection]
invalidBranches =
    [ Rejection
        "a later kind listed twice"
        "rule:profile-answer"
        (evidenceList True ["protocol-parameters", "protocol-parameters"])
        "listed twice"
    , Rejection
        "a later kind in a profile that binds no points"
        "rule:profile-answer"
        (evidenceList False ["era-history"])
        "binds no points"
    , Rejection
        "an outputs witness of protocol parameters"
        "rule:outputs-answer"
        (witnessKind "protocol-parameters")
        "unknown name protocol-parameters"
    , Rejection
        "an outputs witness of the era history"
        "rule:outputs-answer"
        (witnessKind "era-history")
        "unknown name era-history"
    , Rejection
        "an outputs witness of an unknown asset kind"
        "rule:outputs-answer"
        (witnessKind "asset-nonsense")
        "unknown name asset-nonsense"
    ]

-- ---------------------------------------------------------------------
-- Objects of version two, built here and compared with their wire form

{- | The corpus of version two is the authority. These cases state, from the
data model of the format, the encoding of what version two adds: the network
and the point of a request, the network and the point of a state answer, the
found and not-found entries, the walk and the profile and points answers. The
expected bytes are written as generic CBOR terms in canonical key order,
never produced by the encoder under test.
-}
versionTwo :: Spec
versionTwo = do
    describe "requests carry the network, state reads the point" $ do
        encodes
            "a state read at the tip"
            requestCodec
            (RequestProtocolParameters (ProtocolParametersRequest net AtTip))
            ( TMap
                [ (TString "at", TList [TString "tip"])
                , (TString "network", TInt 1)
                , (TString "operation", TString "protocol-parameters")
                ]
            )
        encodes
            "a state read at a named point"
            requestCodec
            (RequestNetworkTime (NetworkTimeRequest net (AtPoint point)))
            ( TMap
                [ (TString "at", TList [TString "point", pointTerm])
                , (TString "network", TInt 1)
                , (TString "operation", TString "network-time")
                ]
            )
        encodes
            "an archive read names no point"
            requestCodec
            (RequestTransactions (TransactionsRequest net (txA :| [])))
            ( TMap
                [ (TString "tx-ids", TList [TBytes (idBytes txA)])
                , (TString "network", TInt 1)
                , (TString "operation", TString "transactions")
                ]
            )
        encodes
            "a provider read names only the network"
            requestCodec
            (RequestPoints (PointsRequest net))
            ( TMap
                [ (TString "network", TInt 1)
                , (TString "operation", TString "points")
                ]
            )
        encodes
            "the profile query"
            requestCodec
            (RequestProfile (ProfileRequest net))
            ( TMap
                [ (TString "network", TInt 1)
                , (TString "operation", TString "profile")
                ]
            )
        rejectsWhen
            "a request without its network"
            requestCodec
            (RequestTip (TipRequest net))
            (dropKey "network")
            "missing key network"
        rejectsWhen
            "a state read without its point"
            requestCodec
            (RequestProtocolParameters (ProtocolParametersRequest net AtTip))
            (dropKey "at")
            "missing key at"
        rejectsWhen
            "an archive read that names a point"
            requestCodec
            (RequestTransactions (TransactionsRequest net (txA :| [])))
            (addKey "at" (TList [TString "tip"]))
            "unknown key at"
        rejectsWhen
            "the operation that opened a session"
            requestCodec
            (RequestTip (TipRequest net))
            (setKey "operation" (TString "acquire"))
            "unknown operation acquire"
    describe "answers state the network and the point" $ do
        encodes
            "a state answer bound to a point"
            answerCodec
            ( AnswerScriptRegistered
                (OperationAnswer net (AtPoint point) True ())
            )
            ( TMap
                [ (TString "at", TList [TString "point", pointTerm])
                , (TString "value", TBool True)
                , (TString "network", TInt 1)
                , (TString "operation", TString "script-registered")
                ]
            )
        encodes
            "a state answer bound to the tip"
            answerCodec
            (AnswerScriptRegistered (OperationAnswer net AtTip False ()))
            ( TMap
                [ (TString "at", TList [TString "tip"])
                , (TString "value", TBool False)
                , (TString "network", TInt 1)
                , (TString "operation", TString "script-registered")
                ]
            )
        rejectsWhen
            "an outputs answer at the tip with a witness"
            answerCodec
            ( AnswerOutputs
                ( OperationAnswer
                    net
                    (AtPoint point)
                    []
                    ( Just
                        ( TreeEvidence TreeAddressMembership (BS.replicate 32 1) (Proof "p")
                            :| []
                        )
                    )
                )
            )
            (setKey "at" (TList [TString "tip"]))
            "witness"
        rejectsWhen
            "a network time answer at the tip with a witness"
            answerCodec
            ( AnswerNetworkTime
                ( OperationAnswer
                    net
                    (AtPoint point)
                    ( NetworkTime
                        0
                        (EraSummary (EraBound 0 0 0) Nothing 432000 1000 129600 :| [])
                    )
                    (Just (EraHistoryEvidence (Proof "p") :| []))
                )
            )
            (setKey "at" (TList [TString "tip"]))
            "witness"
        encodes
            "an outputs answer at the tip without a witness"
            answerCodec
            (AnswerOutputs (OperationAnswer net AtTip [] Nothing))
            ( TMap
                [ (TString "at", TList [TString "tip"])
                , (TString "value", TList [])
                , (TString "network", TInt 1)
                , (TString "operation", TString "outputs")
                ]
            )
        rejectsWhen
            "a state answer without the point it was bound to"
            answerCodec
            (AnswerScriptRegistered (OperationAnswer net AtTip True ()))
            (dropKey "at")
            "missing key at"
        rejectsWhen
            "an answer that names a session"
            answerCodec
            (AnswerServedNetwork (OperationAnswer net AtTip net ()))
            (addKey "session-id" (TString "s"))
            "unknown key session-id"
        rejectsWhen
            "an archive answer without the point it was read at"
            answerCodec
            ( AnswerTransactions
                (OperationAnswer net AtTip (TransactionNotFound :| []) ())
            )
            (dropKey "at")
            "missing key at"
        rejectsWhen
            "a provider answer without its network"
            answerCodec
            (AnswerServedNetwork (OperationAnswer net AtTip net ()))
            (dropKey "network")
            "missing key network"
        encodes
            "transactions found and not found, in order"
            answerCodec
            ( AnswerTransactions
                ( OperationAnswer
                    net
                    (AtPoint point)
                    ( TransactionFound materialA
                        :| [TransactionNotFound, TransactionFound materialB]
                    )
                    ()
                )
            )
            ( TMap
                [ (TString "at", TList [TString "point", pointTerm])
                ,
                    ( TString "value"
                    , TList
                        [ TList [TString "found", materialTerm materialA]
                        , TList [TString "not-found"]
                        , TList [TString "found", materialTerm materialB]
                        ]
                    )
                , (TString "network", TInt 1)
                , (TString "operation", TString "transactions")
                ]
            )
        encodes
            "a lineage walk"
            answerCodec
            ( AnswerLineage
                ( OperationAnswer
                    net
                    (AtPoint point)
                    (LineageWalk [materialA, materialB])
                    ()
                )
            )
            ( TMap
                [ (TString "at", TList [TString "point", pointTerm])
                ,
                    ( TString "value"
                    , TList
                        [ TString "walk"
                        , TList [materialTerm materialA, materialTerm materialB]
                        ]
                    )
                , (TString "network", TInt 1)
                , (TString "operation", TString "lineage")
                ]
            )
        encodes
            "a lineage the archive does not hold"
            answerCodec
            (AnswerLineage (OperationAnswer net AtTip LineageNotFound ()))
            ( TMap
                [ (TString "at", TList [TString "tip"])
                , (TString "value", TList [TString "not-found"])
                , (TString "network", TInt 1)
                , (TString "operation", TString "lineage")
                ]
            )
        encodes
            "the profile"
            answerCodec
            ( AnswerProfile
                ( OperationAnswer
                    net
                    AtTip
                    ( CapabilityProfile
                        { profileBindsPoints = True
                        , profileEvidence = [AddressMembership, EraHistoryKind]
                        , profileWalksLineage = False
                        }
                    )
                    ()
                )
            )
            ( TMap
                [ (TString "at", TList [TString "tip"])
                ,
                    ( TString "value"
                    , TMap
                        [ (TString "version", TInt 2)
                        ,
                            ( TString "evidence"
                            , TList [TString "address-membership", TString "era-history"]
                            )
                        , (TString "binds-points", TBool True)
                        , (TString "walks-lineage", TBool False)
                        ]
                    )
                , (TString "network", TInt 1)
                , (TString "operation", TString "profile")
                ]
            )
        encodes
            "two held points, each with its since-moved and next-move"
            answerCodec
            ( AnswerPoints
                ( OperationAnswer
                    net
                    AtTip
                    [ HeldPoint point 7 (NextMove 1 20)
                    , HeldPoint otherPoint 431 (NextMove 12 240)
                    ]
                    ()
                )
            )
            ( TMap
                [ (TString "at", TList [TString "tip"])
                ,
                    ( TString "value"
                    , TList
                        [ heldTerm point 7 1 20
                        , heldTerm otherPoint 431 12 240
                        ]
                    )
                , (TString "network", TInt 1)
                , (TString "operation", TString "points")
                ]
            )
        encodes
            "no held point"
            answerCodec
            (AnswerPoints (OperationAnswer net AtTip [] ()))
            ( TMap
                [ (TString "at", TList [TString "tip"])
                , (TString "value", TList [])
                , (TString "network", TInt 1)
                , (TString "operation", TString "points")
                ]
            )
    describe "refusals" $ do
        encodes
            "a point the provider does not hold"
            refusalCodec
            ( RefuseUnavailablePoint
                UnavailablePointRefusal
                    { unavailableNetwork = net
                    , unavailablePoint = point
                    }
            )
            ( TMap
                [ (TString "point", pointTerm)
                , (TString "network", TInt 1)
                , (TString "refusal", TString "unavailable-point")
                ]
            )
        rejectsWhen
            "the refusal of a session that is over"
            refusalCodec
            ( RefuseNotCovered
                NotCoveredRefusal{notCoveredOperation = OperationPoints}
            )
            (setKey "refusal" (TString "session-ended"))
            "unknown refusal session-ended"
        encodes
            "not-covered names any of the thirteen operations"
            refusalCodec
            ( RefuseNotCovered
                NotCoveredRefusal{notCoveredOperation = OperationPoints}
            )
            ( TMap
                [ (TString "refusal", TString "not-covered")
                , (TString "operation", TString "points")
                ]
            )
    describe "decode after encode is the identity, for every operation" $
        for_ [minBound .. maxBound :: OperationName] $ \operation ->
            it (show operation) $ do
                let request = requestFor operation
                    bytes = encode requestCodec request
                fmap receivedValue (decode requestCodec bytes)
                    `shouldBe` Right request
  where
    net = Network 1
    point = fixturePoint fixtures
    otherPoint = fixtureOtherPoint fixtures
    ((txA, materialA), (_, materialB)) = case NE.toList (fixtureTransactions fixtures) of
        (a : b : _) -> (a, b)
        _ -> error "two transactions in the fixtures"
    idBytes (TxId b) = b
    pointTerm = chainPointTerm point
    chainPointTerm (ChainPoint slot (BlockHash h)) =
        TMap
            [ (TString "slot", TInt (fromIntegral slot))
            , (TString "block-hash", TBytes h)
            ]
    heldTerm p since blocks seconds =
        TMap
            [ (TString "point", chainPointTerm p)
            ,
                ( TString "next-move"
                , TMap
                    [(TString "blocks", TInt blocks), (TString "seconds", TInt seconds)]
                )
            , (TString "since-moved", TInt since)
            ]
    materialTerm
        TxMaterial
            { txBody = TransactionBody b
            , txWitnesses = WitnessSet w
            , txAuxiliary
            , txValid
            } =
            TMap
                ( [(TString "body", TBytes b), (TString "valid", TBool txValid)]
                    <> [ (TString "auxiliary", TBytes a)
                       | Just (AuxiliaryData a) <- [txAuxiliary]
                       ]
                    <> [(TString "witnesses", TBytes w)]
                )
    encodes :: (Eq a, Show a) => String -> Codec a -> a -> Term -> Spec
    encodes name codec value term = it ("encodes " <> name) $ do
        let wire = writeTerm term
        encode codec value `shouldBe` wire
        fmap receivedValue (decode codec wire) `shouldBe` Right value
        fmap reemit (decode codec wire) `shouldBe` Right wire
    -- A rejection case: the object is valid, one edit makes it invalid, and
    -- the decoder refuses it for the reason named and for no other.
    rejectsWhen
        :: (Eq a, Show a)
        => String
        -> Codec a
        -> a
        -> (Term -> Term)
        -> String
        -> Spec
    rejectsWhen name codec base edit reason = it ("rejects " <> name) $ do
        let wire = encode codec base
        fmap receivedValue (decode codec wire) `shouldBe` Right base
        term <- orFail (readTerm wire)
        let edited = writeTerm (edit term)
        edited `shouldNotBe` wire
        case decode codec edited of
            Right _ -> expectationFailure "the decoder accepted the bytes"
            Left (DecodeError why)
                | reason `isInfixOf` T.unpack why -> pure ()
                | otherwise ->
                    expectationFailure
                        ( "rejected for another reason than "
                            <> show reason
                            <> ": "
                            <> T.unpack why
                        )
    dropKey key = \case
        TMap pairs -> TMap [(k, v) | (k, v) <- pairs, k /= TString key]
        other -> other
    addKey key value = \case
        TMap pairs -> TMap (pairs <> [(TString key, value)])
        other -> other
    setKey key value = \case
        TMap pairs ->
            TMap [(k, if k == TString key then value else v) | (k, v) <- pairs]
        other -> other
