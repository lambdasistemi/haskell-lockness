{- |
Module      : Lockness.Seam.BodySpec
Description : What a transaction body is read for: inputs, outputs, held assets, mint
Copyright   : (c) lambdasistemi, 2026
License     : Apache-2.0

Every body here is written item by item by "Lockness.Seam.Build", in the
forms the format can carry: inputs as an array or a set, outputs as arrays or
maps, definite and indefinite lengths, integers wider than they need to be.
What a test expects of the reader is read from the bytes the builder wrote.
-}
module Lockness.Seam.BodySpec
    ( spec
    ) where

import Control.Monad (forM_)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Word (Word64)
import Lockness.Seam.Body
import Lockness.Seam.Build
import Lockness.Seam.Objects
import Test.Hspec
    ( Expectation
    , Spec
    , describe
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    )

txid :: Char -> ByteString
txid c = BS.replicate 32 (fromIntegral (fromEnum c))

ref :: Char -> Word64 -> TxInput
ref c = TxInput (TxId (txid c))

item :: Char -> Word64 -> ByteString
item c n = input (txid c) (uint n)

policyA, policyB, nameX, nameY :: ByteString
policyA = BS.replicate 28 0xaa
policyB = BS.replicate 28 0xbb
nameX = "token-x"
nameY = "token-y"

assetAX :: Asset
assetAX = Asset (PolicyId policyA) (AssetName nameX)

address :: ByteString
address = BS.replicate 29 0x61

material :: Bool -> ByteString -> TxMaterial
material valid theBody =
    TxMaterial
        { txBody = TransactionBody theBody
        , txWitnesses = WitnessSet (mapOf [])
        , txAuxiliary = Nothing
        , txValid = valid
        }

refusing :: (Show a) => String -> Either T.Text a -> Expectation
refusing what =
    either
        (const (pure ()))
        (\r -> expectationFailure (what <> ": read as " <> show r))

orFail :: (Show e) => Either e a -> (a -> Expectation) -> Expectation
orFail result k = either (expectationFailure . show) k result

spec :: Spec
spec = describe "Lockness.Seam.Body" $ do
    describe "spent inputs" $ do
        let spends bytes = spentInputs (material True bytes)
        it "reads the inputs of an array, in order" $
            spends (body [(0, array [item 'a' 0, item 'b' 3, item 'c' 1])])
                `shouldBe` Right [ref 'a' 0, ref 'b' 3, ref 'c' 1]
        it "reads the inputs of a set under tag 258" $
            spends
                (body [(0, tagged 258 (array [item 'a' 0, item 'b' 3]))])
                `shouldBe` Right [ref 'a' 0, ref 'b' 3]
        it "reads indefinite arrays and sets" $ do
            spends (body [(0, arrayIndefinite [item 'a' 0, item 'b' 3])])
                `shouldBe` Right [ref 'a' 0, ref 'b' 3]
            spends
                (body [(0, tagged 258 (arrayIndefinite [item 'a' 0, item 'b' 3]))])
                `shouldBe` Right [ref 'a' 0, ref 'b' 3]
        it "reads an index written in eight bytes" $
            spends (body [(0, array [input (txid 'a') (wideUint 2)])])
                `shouldBe` Right [ref 'a' 2]
        it
            "finds the inputs whatever the order and the length form of the body map"
            $ do
                let entries =
                        [ (1, array [])
                        , (2, uint 5)
                        , (0, array [item 'a' 4])
                        ]
                spends (body entries) `shouldBe` Right [ref 'a' 4]
                spends (mapIndefinite [(uint k, v) | (k, v) <- entries])
                    `shouldBe` Right [ref 'a' 4]
        it "refuses a body without inputs" $
            spends (body [(1, array [])]) `shouldSatisfy` isLeft'
        it "refuses an input whose id is not 32 bytes" $
            spends
                ( body
                    [(0, array [input (BS.replicate 31 1) (uint 0)])]
                )
                `shouldSatisfy` isLeft'
        it "refuses bytes that are not a body" $ do
            spends (BS.take 10 (body [(0, array [item 'a' 0])]))
                `shouldSatisfy` isLeft'
            spends (array []) `shouldSatisfy` isLeft'
        describe "a transaction whose validity flag is false" $ do
            let entries =
                    [ (0, array [item 'a' 0, item 'b' 1])
                    , (13, array [item 'c' 2])
                    ]
            it "spends its collateral inputs and not its inputs" $
                spentInputs (material False (body entries))
                    `shouldBe` Right [ref 'c' 2]
            it "reads the collateral of a set, indefinite" $
                spentInputs
                    ( material
                        False
                        ( body
                            [ (0, array [item 'a' 0])
                            , (13, tagged 258 (arrayIndefinite [item 'c' 2, item 'd' 0]))
                            ]
                        )
                    )
                    `shouldBe` Right [ref 'c' 2, ref 'd' 0]
            it "a valid transaction does not spend its collateral" $
                spentInputs (material True (body entries))
                    `shouldBe` Right [ref 'a' 0, ref 'b' 1]
            it "spends nothing when it names no collateral" $
                spentInputs (material False (body [(0, array [item 'a' 0])]))
                    `shouldBe` Right []

    describe "outputs created" $ do
        let wide = legacyOutput address (coinValue (wideUint 7)) []
            plain =
                legacyOutput
                    address
                    (coinValue (uint 1500000))
                    [byteString (BS.replicate 32 3)]
            asMap =
                mapOutput
                    address
                    (coinValue (uint 2))
                    [(2, array [uint 1, byteString "d"])]
            indefinite =
                arrayIndefinite
                    [ byteString address
                    , assetValue (uint 9) [(policyA, [(nameX, wideUint 1)])]
                    ]
            indefiniteMap =
                mapIndefinite
                    [ (uint 0, byteString address)
                    , (uint 1, coinValue (uint 3))
                    ]
            outs = [wide, plain, asMap, indefinite, indefiniteMap]
        it "gives every output as the bytes the body holds, with its position" $
            orFail
                (outputsOf (material True (body [(1, array outs)])))
                (`shouldBe` zip [0 ..] (map Output outs))
        it
            "does not write the bytes again: wide and indefinite forms stay as received"
            $ orFail
                (outputsOf (material True (body [(1, arrayIndefinite outs)])))
                ( \found ->
                    map ((\(Output o) -> o) . snd) found `shouldBe` outs
                )
        it
            "gives the collateral return alone, after the regular outputs, when the validity flag is false"
            $ do
                let theBody =
                        body
                            [ (1, array [wide, plain])
                            , (16, asMap)
                            ]
                outputsOf (material False theBody)
                    `shouldBe` Right [(2, Output asMap)]
                orFail
                    (outputsOf (material True theBody))
                    (`shouldBe` [(0, Output wide), (1, Output plain)])
        it
            "gives no output for an invalid transaction without a collateral return"
            $ outputsOf (material False (body [(1, array [wide])]))
                `shouldBe` Right []
        it "refuses a body without outputs" $
            outputsOf (material True (body [(0, array [])]))
                `shouldSatisfy` isLeft'

    describe "an output holds an asset" $ do
        let holds asset valueItem = holdsAsset asset (Output (legacyOutput address valueItem []))
            value q = assetValue (uint 2) [(policyA, [(nameX, q), (nameY, uint 7)])]
        it "holds it when its quantity is positive, in any width" $ do
            holds assetAX (value (uint 1)) `shouldBe` Right True
            holds assetAX (value (wideUint 1)) `shouldBe` Right True
            holds assetAX (value (uint 5000000000)) `shouldBe` Right True
        it
            "refuses a quantity of zero in an output: the value is not one the ledger admits"
            $ holds assetAX (value (uint 0)) `shouldSatisfy` isLeft'
        it "does not hold it when only the policy or only the name matches" $ do
            holds
                (Asset (PolicyId policyA) (AssetName "token-z"))
                (value (uint 1))
                `shouldBe` Right False
            holds (Asset (PolicyId policyB) (AssetName nameX)) (value (uint 1))
                `shouldBe` Right False
        it "holds an asset whose name is empty" $
            holds
                (Asset (PolicyId policyB) (AssetName ""))
                (assetValue (uint 1) [(policyB, [("", uint 1)])])
                `shouldBe` Right True
        it "does not hold it in a value of coin only" $
            holds assetAX (coinValue (uint 5)) `shouldBe` Right False
        it "reads the value of a map output and of an indefinite output" $ do
            holdsAsset
                assetAX
                (Output (mapOutput address (value (uint 1)) [(2, uint 0)]))
                `shouldBe` Right True
            holdsAsset
                assetAX
                (Output (arrayIndefinite [byteString address, value (uint 1)]))
                `shouldBe` Right True
            holdsAsset
                assetAX
                ( Output
                    ( mapIndefinite
                        [(uint 0, byteString address), (uint 1, value (uint 1))]
                    )
                )
                `shouldBe` Right True
        it "reads the output of the era with a datum hash after the value" $
            holdsAsset
                assetAX
                ( Output
                    (legacyOutput address (value (uint 1)) [byteString (BS.replicate 32 9)])
                )
                `shouldBe` Right True
        it "refuses bytes that are not an output" $ do
            holdsAsset assetAX (Output (BS.pack [0x82, 0x40]))
                `shouldSatisfy` isLeft'
            holdsAsset assetAX (Output (uint 3)) `shouldSatisfy` isLeft'

    describe "the quantity minted" $ do
        let minted asset entries =
                mintedOf asset (material True (body entries))
            inputs = (0, array [item 'a' 0])
        it "is the quantity under the policy and name" $
            minted
                assetAX
                [ inputs
                , (9, mintItem [(policyA, [(nameX, uint 1), (nameY, uint 4)])])
                ]
                `shouldBe` Right 1
        it "is negative for a burn" $
            minted
                assetAX
                [inputs, (9, mintItem [(policyA, [(nameX, negative 2)])])]
                `shouldBe` Right (-3)
        it "is zero when the body mints nothing, or only other assets" $ do
            minted assetAX [inputs] `shouldBe` Right 0
            minted
                assetAX
                [ inputs
                ,
                    ( 9
                    , mintItem [(policyB, [(nameX, uint 9)]), (policyA, [(nameY, uint 5)])]
                    )
                ]
                `shouldBe` Right 0
        it
            "is zero for an invalid transaction: its mint has no effect"
            $ do
                let entries = [inputs, (9, mintItem [(policyA, [(nameX, uint 1)])])]
                mintedOf assetAX (material False (body entries)) `shouldBe` Right 0
                mintedOf assetAX (material False (body [inputs, (9, uint 1)]))
                    `shouldBe` Right 0
                mintedOf assetAX (material True (body entries)) `shouldBe` Right 1
        it "is read in full at the ends of the signed 64-bit range" $ do
            minted
                assetAX
                [ inputs
                , (9, mintItem [(policyA, [(nameX, uint 9223372036854775807)])])
                ]
                `shouldBe` Right 9223372036854775807
            minted
                assetAX
                [ inputs
                , (9, mintItem [(policyA, [(nameX, negative 9223372036854775807)])])
                ]
                `shouldBe` Right (-9223372036854775808)
        it "refuses a mint that is not a map of maps" $
            minted assetAX [inputs, (9, uint 1)] `shouldSatisfy` isLeft'

    describe
        "a value and a mint are read as the shape the format declares, anywhere in them"
        $ do
            let p28 = BS.replicate 28 7
                other = BS.replicate 28 9
                n = "n"
                genuine = (byteString policyA, mapOf [(byteString nameX, uint 1)])
                -- the entries of a multiasset: a policy and what it maps to
                anAssetsEntry = (byteString other, mapOf [(byteString n, uint 3)])
                -- shapes both an output and a mint refuse, as one policy entry
                commonShapes :: [(String, (ByteString, ByteString))]
                commonShapes =
                    [
                        ( "a policy of 27 bytes"
                        , (byteString (BS.replicate 27 1), mapOf [(byteString n, uint 1)])
                        )
                    ,
                        ( "a policy of 29 bytes"
                        , (byteString (BS.replicate 29 1), mapOf [(byteString n, uint 1)])
                        )
                    ,
                        ( "a policy that is not bytes"
                        , (uint 7, mapOf [(byteString n, uint 1)])
                        )
                    , ("a policy mapped to an integer", (byteString p28, uint 1))
                    , ("a policy mapped to null", (byteString p28, nullItem))
                    ,
                        ( "a name that is not bytes"
                        , (byteString p28, mapOf [(uint 1, uint 1)])
                        )
                    ,
                        ( "a name of 33 bytes"
                        , (byteString p28, mapOf [(byteString (BS.replicate 33 1), uint 1)])
                        )
                    ,
                        ( "a quantity that is null"
                        , (byteString p28, mapOf [(byteString n, nullItem)])
                        )
                    ,
                        ( "a quantity that is text"
                        , (byteString p28, mapOf [(byteString n, BS.pack [0x61, 0x31])])
                        )
                    ]
                outputShapes :: [(String, (ByteString, ByteString))]
                outputShapes =
                    commonShapes
                        <> [
                               ( "a quantity of zero"
                               , (byteString p28, mapOf [(byteString n, uint 0)])
                               )
                           ,
                               ( "a negative quantity"
                               , (byteString p28, mapOf [(byteString n, negative 0)])
                               )
                           ,
                               ( "a quantity over 64 bits"
                               ,
                                   ( byteString p28
                                   , mapOf
                                        [(byteString n, tagged 2 (byteString (BS.pack (1 : replicate 8 0))))]
                                   )
                               )
                           ]
                mintShapes :: [(String, (ByteString, ByteString))]
                mintShapes =
                    commonShapes
                        <> [
                               ( "a quantity of zero"
                               , (byteString p28, mapOf [(byteString n, uint 0)])
                               )
                           ,
                               ( "a quantity over int64"
                               , (byteString p28, mapOf [(byteString n, uint 9223372036854775808)])
                               )
                           ,
                               ( "a quantity under int64"
                               , (byteString p28, mapOf [(byteString n, negative 9223372036854775808)])
                               )
                           ]
                -- where the malformed entry stands among the others
                placings
                    :: (ByteString, ByteString) -> [(String, [(ByteString, ByteString)])]
                placings bad =
                    [ ("beside the entry of the asset asked, after it", [genuine, bad])
                    , ("beside the entry of the asset asked, before it", [bad, genuine])
                    , ("alone, the asset asked not named", [bad])
                    , ("among entries of other assets", [anAssetsEntry, bad, anAssetsEntry])
                    ]
                outputWith entries = Output (legacyOutput address (array [uint 2, mapOf entries]) [])
                mintWith entries = material True (body [(0, array [item 'a' 0]), (9, mapOf entries)])
            it
                "refuses a coin that is not an unsigned integer, whatever the assets"
                $ forM_
                    [ nullItem
                    , BS.pack [0x61, 0x31]
                    , negative 0
                    , byteString "1"
                    , tagged 2 (byteString (BS.pack (1 : replicate 8 0)))
                    ]
                $ \coin -> do
                    holdsAsset
                        assetAX
                        (Output (legacyOutput address (array [coin, mapOf [genuine]]) []))
                        `shouldSatisfy` isLeft'
                    holdsAsset
                        assetAX
                        (Output (legacyOutput address coin []))
                        `shouldSatisfy` isLeft'
            it "refuses an output whose assets are not a map" $
                forM_ [nullItem, uint 3, array [genuine `seq` uint 1]] $ \assets ->
                    holdsAsset
                        assetAX
                        (Output (legacyOutput address (array [uint 2, assets]) []))
                        `shouldSatisfy` isLeft'
            it "refuses a value of another shape than a coin or a coin and assets"
                $ forM_
                    [ nullItem
                    , byteString "x"
                    , array [uint 1]
                    , array [uint 1, mapOf [], uint 2]
                    ]
                $ \v ->
                    holdsAsset assetAX (Output (legacyOutput address v []))
                        `shouldSatisfy` isLeft'
            it
                "refuses a malformed entry of an output wherever it stands, the asset asked present or not"
                $ forM_ outputShapes
                $ \(what, bad) ->
                    forM_ (placings bad) $ \(where', entries) ->
                        refusing
                            (what <> ", " <> where')
                            (holdsAsset assetAX (outputWith entries))
            it
                "refuses a malformed entry of a mint wherever it stands, the asset asked present or not"
                $ forM_ mintShapes
                $ \(what, bad) ->
                    forM_ (placings bad) $ \(where', entries) ->
                        refusing
                            (what <> ", " <> where')
                            (mintedOf assetAX (mintWith entries))
            it
                "refuses a mint that is not a map, or whose entry is not a map of names"
                $ do
                    mintedOf
                        assetAX
                        (material True (body [(0, array [item 'a' 0]), (9, nullItem)]))
                        `shouldSatisfy` isLeft'
                    mintedOf assetAX (mintWith [(byteString policyA, uint 1)])
                        `shouldSatisfy` isLeft'
            it
                "still reads a well-formed value and mint beside entries of other assets"
                $ do
                    holdsAsset
                        assetAX
                        ( outputWith
                            [ anAssetsEntry
                            , genuine
                            ,
                                ( byteString policyB
                                , mapOf
                                    [(byteString "", uint 1), (byteString (BS.replicate 32 1), uint 2)]
                                )
                            ]
                        )
                        `shouldBe` Right True
                    mintedOf
                        assetAX
                        ( mintWith
                            [ anAssetsEntry
                            , (byteString policyA, mapOf [(byteString nameX, negative 4)])
                            ]
                        )
                        `shouldBe` Right (-5)

    describe "the parts of a transaction and its outputs, as received" $ do
        let theBody =
                body [(1, array [legacyOutput address (coinValue (wideUint 5)) []])]
            witnesses = mapOf [(uint 0, array [byteString "vkey"])]
            aux = mapOf [(uint 674, byteString "note")]
        it "cuts the four parts of a transaction" $
            splitTransaction (transaction theBody witnesses True (Just aux))
                `shouldBe` Right (Parts theBody witnesses True (Just aux))
        it "cuts a transaction without auxiliary data and with the flag false" $
            splitTransaction (transaction theBody witnesses False Nothing)
                `shouldBe` Right (Parts theBody witnesses False Nothing)
        it "refuses what is not a transaction" $
            splitTransaction (array [theBody]) `shouldSatisfy` isLeft'
        it "cuts the outputs and the collateral return of a body" $ do
            let o1 = legacyOutput address (coinValue (uint 1)) []
                o2 = mapOutput address (coinValue (wideUint 2)) []
                ret = legacyOutput address (coinValue (uint 3)) []
            bodyOutputs (body [(1, array [o1, o2]), (16, ret)])
                `shouldBe` Right (Outputs [o1, o2] (Just ret))
            bodyOutputs (body [(1, arrayIndefinite [o1])])
                `shouldBe` Right (Outputs [o1] Nothing)
        it "refuses a body that lists its outputs twice or not at all" $ do
            bodyOutputs (body [(0, array [])]) `shouldSatisfy` isLeft'
            bodyOutputs (body [(1, array []), (1, array [])])
                `shouldSatisfy` isLeft'
  where
    isLeft' = either (not . T.null . T.pack . show) (const False)
