{- |
Module      : Lockness.Seam.Corpus
Description : The pinned Lockness example corpus, read from its directory
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

The example corpus of the seam data format, version one, as pinned by the
flake input @lockness@. The directory comes from the environment variable
'corpusVariable'; the manifest is read from it and the examples are found by
listing the directory, never by naming members here.
-}
module Lockness.Seam.Corpus
    ( -- * The manifest
      Verdict (..)
    , Example (..)
    , Slice (..)
    , Manifest (..)

      -- * The corpus on disk
    , Corpus (..)
    , corpusVariable
    , loadCorpus
    , loadCorpusFrom
    , exampleBytes
    , valid
    , invalid

      -- * Consistency of the manifest, the directory and the decoders
    , corpusProblems
    , unionOf
    , unionAlternatives

      -- * Editing an example
    , readTerm
    , writeTerm
    , editAt
    ) where

import Codec.CBOR.Read (deserialiseFromBytes)
import Codec.CBOR.Term (Term (..), decodeTerm, encodeTerm)
import Codec.CBOR.Write (toLazyByteString)
import Control.Monad (forM)
import Data.Aeson
    ( FromJSON (..)
    , eitherDecodeStrict
    , withObject
    , withText
    , (.!=)
    , (.:)
    , (.:?)
    )
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (isSuffixOf, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory
    ( doesDirectoryExist
    , doesFileExist
    , listDirectory
    )
import System.Environment (lookupEnv)
import System.FilePath (takeExtension, (</>))

-- | What the manifest expects of a decoder.
data Verdict = Accept | Reject
    deriving stock (Eq, Show)

instance FromJSON Verdict where
    parseJSON = withText "verdict" $ \case
        "accept" -> pure Accept
        "reject" -> pure Reject
        other -> fail ("unknown verdict " <> T.unpack other)

-- | One example of the manifest.
data Example = Example
    { examplePath :: FilePath
    , exampleRule :: Text
    , exampleVerdict :: Verdict
    , exampleBase :: Maybe FilePath
    -- ^ for an invalid example, the valid one it changes
    }
    deriving stock (Eq, Show)

instance FromJSON Example where
    parseJSON = withObject "example" $ \o ->
        Example
            <$> o .: "path"
            <*> o .: "rule"
            <*> o .: "expect"
            <*> o .:? "base"

-- | An output of an example that is a slice of a transaction body.
data Slice = Slice
    { sliceExample :: FilePath
    , sliceEntry :: Int
    , sliceOf :: FilePath
    , sliceTransaction :: Int
    , sliceOutput :: Int
    }
    deriving stock (Eq, Show)

instance FromJSON Slice where
    parseJSON = withObject "slice" $ \o ->
        Slice
            <$> o .: "example"
            <*> o .: "entry"
            <*> o .: "of"
            <*> o .: "transaction"
            <*> o .: "output"

-- | The manifest of the corpus.
data Manifest = Manifest
    { manifestExamples :: [Example]
    , manifestTopLevelRules :: [Text]
    , manifestSlices :: [Slice]
    }
    deriving stock (Eq, Show)

instance FromJSON Manifest where
    parseJSON = withObject "manifest" $ \o ->
        Manifest
            <$> o .: "examples"
            <*> o .:? "top-level-rules" .!= []
            <*> o .:? "slices" .!= []

-- | The corpus: its manifest, every file it holds and the CDDL.
data Corpus = Corpus
    { corpusManifest :: Manifest
    , corpusFiles :: [FilePath]
    -- ^ every file under @examples/valid@ and @examples/invalid@
    , corpusContents :: Map FilePath ByteString
    -- ^ the bytes of every @.cbor@ file, by path under @examples/@
    , corpusCddl :: Text
    }

-- | The environment variable holding the corpus directory.
corpusVariable :: String
corpusVariable = "LOCKNESS_SEAM_CORPUS"

-- | Read the corpus from the directory the environment variable names.
loadCorpus :: IO (Either String Corpus)
loadCorpus = lookupEnv corpusVariable >>= loadCorpusFrom

{- | Read the corpus from a directory, or say why it cannot be read. A
missing variable, a missing directory and an empty directory are failures.
-}
loadCorpusFrom :: Maybe FilePath -> IO (Either String Corpus)
loadCorpusFrom Nothing =
    pure (Left (corpusVariable <> " is not set"))
loadCorpusFrom (Just dir) = do
    present <- doesDirectoryExist dir
    if not present
        then pure (Left (dir <> " is not a directory"))
        else do
            let manifestPath = dir </> "examples" </> "manifest.json"
            hasManifest <- doesFileExist manifestPath
            if not hasManifest
                then pure (Left (manifestPath <> " does not exist"))
                else do
                    parsed <- eitherDecodeStrict <$> BS.readFile manifestPath
                    files <- fmap concat . forM ["valid", "invalid"] $ \sub -> do
                        let subDir = dir </> "examples" </> sub
                        there <- doesDirectoryExist subDir
                        if there
                            then map (sub </>) . sort <$> listDirectory subDir
                            else pure []
                    contents <-
                        fmap Map.fromList . forM (filter isCbor files) $ \f ->
                            (,) f <$> BS.readFile (dir </> "examples" </> f)
                    cddl <- BS.readFile (dir </> "seam.cddl")
                    pure $ case parsed of
                        Left err -> Left ("manifest.json: " <> err)
                        Right manifest ->
                            Right
                                Corpus
                                    { corpusManifest = manifest
                                    , corpusFiles = files
                                    , corpusContents = contents
                                    , corpusCddl = TE.decodeUtf8 cddl
                                    }

isCbor :: FilePath -> Bool
isCbor = (== ".cbor") . takeExtension

-- | The bytes of an example, by its manifest path.
exampleBytes :: Corpus -> FilePath -> Maybe ByteString
exampleBytes corpus path = Map.lookup path (corpusContents corpus)

-- | The examples a decoder must accept.
valid :: Corpus -> [Example]
valid =
    filter ((== Accept) . exampleVerdict)
        . manifestExamples
        . corpusManifest

-- | The examples a decoder must reject.
invalid :: Corpus -> [Example]
invalid =
    filter ((== Reject) . exampleVerdict)
        . manifestExamples
        . corpusManifest

{- | What is inconsistent between the manifest, the files of the directory
and the rules a decoder offers. Empty when the three agree.
-}
corpusProblems
    :: Manifest
    -> [FilePath]
    -- ^ every file found under @valid@ and @invalid@
    -> [Text]
    -- ^ the rules a decoder exists for
    -> [String]
corpusProblems manifest files rules =
    concat
        [ [ "the manifest lists no example"
          | null examples
          ]
        , [ "the directory holds no example file"
          | null files
          ]
        , [ "example file not in the manifest: " <> f
          | f <- cbors
          , f `notElem` listed
          ]
        , [ "manifest entry without a file: " <> p
          | p <- listed
          , p `notElem` cbors
          ]
        , [ "rendering without a binary: " <> f
          | f <- files
          , ".diag" `isSuffixOf` f
          , swapExtension f `notElem` cbors
          ]
        , [ "binary without a rendering: " <> f
          | f <- cbors
          , swapExtension f `notElem` files
          ]
        , [ "path listed twice: " <> p
          | (p, n) <-
                Map.toList (Map.fromListWith (+) [(p, 1 :: Int) | p <- listed])
          , n > 1
          ]
        , [ "rule without a decoder: " <> T.unpack r
          | r <- uniq (map exampleRule examples <> manifestTopLevelRules manifest)
          , r `notElem` rules
          ]
        , [ "example in the wrong directory: " <> examplePath e
          | e <- examples
          , let dir = takeWhile (/= '/') (examplePath e)
          , dir /= (if exampleVerdict e == Accept then "valid" else "invalid")
          ]
        , [ "base is not a valid example: " <> examplePath e
          | e <- examples
          , exampleVerdict e == Reject
          , maybe
                True
                ( `notElem`
                    map examplePath (filter ((== Accept) . exampleVerdict) examples)
                )
                (exampleBase e)
          ]
        , [ "slice names an unlisted example: " <> p
          | s <- manifestSlices manifest
          , p <- [sliceExample s, sliceOf s]
          , p `notElem` listed
          ]
        ]
  where
    examples = manifestExamples manifest
    listed = map examplePath examples
    cbors = filter isCbor files
    swapExtension f = take (length f - 5) f <> (if isCbor f then ".diag" else ".cbor")
    uniq = Set.toList . Set.fromList

{- | The union a rule is an alternative of: @request@ for the inputs,
@answer@ for the answers, @refusal@ for the refusals.
-}
unionOf :: Text -> Maybe Text
unionOf rule
    | rule == "acquisition" = Just "request"
    | "-request" `T.isSuffixOf` rule = Just "request"
    | "-answer" `T.isSuffixOf` rule = Just "answer"
    | "-refusal" `T.isSuffixOf` rule = Just "refusal"
    | otherwise = Nothing

{- | The alternatives of a union rule as the CDDL writes it: the first name
after @=@ and every name after a @/@, up to the blank line that ends the
rule.
-}
unionAlternatives :: Text -> Text -> [Text]
unionAlternatives cddl rule =
    case dropWhile (not . startsRule) (T.lines cddl) of
        [] -> []
        (_ : rest) ->
            concatMap alternative (takeWhile (not . T.null . T.strip) rest)
  where
    startsRule l = (rule <> " =") `T.isPrefixOf` l
    alternative l = case T.words (T.strip (T.takeWhile (/= ';') l)) of
        ("/" : name : _) -> [name]
        _ -> []

-- | Decode the CBOR of an example into its generic form.
readTerm :: ByteString -> Either String Term
readTerm bytes = case deserialiseFromBytes decodeTerm (LBS.fromStrict bytes) of
    Left err -> Left (show err)
    Right (rest, term)
        | LBS.null rest -> Right term
        | otherwise -> Left "bytes after the object"

-- | The deterministic CBOR of a generic term.
writeTerm :: Term -> ByteString
writeTerm = LBS.toStrict . toLazyByteString . encodeTerm

{- | Change the term at a path of map keys; a path that does not exist is
an error, so an edit cannot silently miss.
-}
editAt :: [Text] -> (Term -> Term) -> Term -> Either String Term
editAt [] f term = Right (f term)
editAt (key : rest) f (TMap pairs)
    | any isKey pairs = TMap <$> traverse step pairs
  where
    isKey (TString k, _) = k == key
    isKey _ = False
    step (k, v)
        | isKey (k, v) = (,) k <$> editAt rest f v
        | otherwise = Right (k, v)
editAt (key : _) _ _ = Left ("no key " <> T.unpack key)
