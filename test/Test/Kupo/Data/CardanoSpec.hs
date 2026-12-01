-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

{-# LANGUAGE PatternSynonyms #-}

module Test.Kupo.Data.CardanoSpec
    ( spec
    ) where

import Kupo.Prelude

import Kupo.Data.Cardano
    ( BinaryData
    , Metadata
    , Script
    , ScriptHash
    , addressFromBytes
    , assetNameFromText
    , assetNameToText
    , binaryDataToBytes
    , datumHashFromText
    , datumHashToText
    , fromAllegraMetadata
    , fromAllegraScript
    , fromAlonzoData
    , fromAlonzoMetadata
    , fromAlonzoScript
    , fromBabbageData
    , fromBabbageMetadata
    , fromBabbageOutput
    , fromBabbageScript
    , fromConwayData
    , fromConwayMetadata
    , fromConwayOutput
    , fromConwayScript
    , fromDijkstraData
    , fromMaryMetadata
    , fromMaryScript
    , fromShelleyMetadata
    , hasMetadataTag
    , hashBinaryData
    , hashMetadata
    , hashScript
    , headerHashFromText
    , metadataFromJson
    , metadataFromText
    , metadataHashFromText
    , metadataHashToText
    , metadataToJson
    , metadataToText
    , outputReferenceFromText
    , outputReferenceToText
    , pattern GenesisPoint
    , pointFromText
    , pointToText
    , policyIdFromText
    , policyIdToText
    , scriptFromAllegraAuxiliaryData
    , scriptFromAlonzoAuxiliaryData
    , scriptFromBytes
    , scriptHashFromBytes
    , scriptHashFromText
    , scriptHashToBytes
    , scriptHashToText
    , scriptToBytes
    , scriptsFromOutputs
    , slotNoFromText
    , slotNoToText
    , unsafeAssetNameFromBytes
    , unsafeMetadataHashFromBytes
    , unsafeScriptHashFromBytes
    )
import Test.Hspec
    ( Expectation
    , Spec
    , context
    , expectationFailure
    , parallel
    , shouldBe
    , shouldSatisfy
    , specify
    )
import Test.Hspec.QuickCheck
    ( prop
    )
import Test.Kupo.Data.Generators
    ( genAssetName
    , genDatumHash
    , genMetadata
    , genNonGenesisPoint
    , genOutputReference
    , genPolicyId
    , genScript
    , genScriptHash
    , genSlotNo
    )
import Test.QuickCheck
    ( Gen
    , arbitrary
    , counterexample
    , forAll
    , property
    , vectorOf
    , (===)
    )

import qualified Cardano.Ledger.Alonzo.Scripts as Ledger.Alonzo
import qualified Cardano.Ledger.Core as Ledger.Core
import qualified Cardano.Ledger.Plutus.Data as Ledger
import qualified Data.Aeson as Json
import qualified Data.Aeson.Encoding as Json
import qualified Data.Aeson.Types as Json
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.Map.Strict as Map
import qualified Kupo.Data.Database as DB

spec :: Spec
spec = parallel $ do
    context "Point" $ do
        specify "origin" $ do
            pointFromText "origin" `shouldBe` Just GenesisPoint
            pointToText GenesisPoint `shouldBe` "origin"

        prop "{slotNo}.{blockHeaderHash}" $
            forAll genNonGenesisPoint $ \pt ->
                pointFromText (pointToText pt) == Just pt

    context "SlotNo" $ do
        prop "∀(s :: SlotNo). slotNoFromText (slotNoToText s) === Just{}" $
            forAll genSlotNo $ \s ->
                slotNoFromText (slotNoToText s) === Just s

    context "DatumHash" $ do
        prop "∀(x :: DatumHash). datumHashFromText (datumHashToText x) === x" $
            forAll genDatumHash $ \x ->
                datumHashFromText (datumHashToText x) === Just x

    context "BinaryData" $ do
        -- Definite-length list; Plutus would re-encode it as an indefinite-length one.
        let bytes = BS.pack [0x82, 0x01, 0x02]
        specify "Alonzo witness datum keeps its on-chain bytes" $
            keepsOnChainBytes @AlonzoEra fromAlonzoData bytes
        specify "Babbage witness datum keeps its on-chain bytes" $
            keepsOnChainBytes @BabbageEra fromBabbageData bytes
        specify "Conway witness datum keeps its on-chain bytes" $
            keepsOnChainBytes @ConwayEra fromConwayData bytes
        specify "Dijkstra witness datum keeps its on-chain bytes" $
            keepsOnChainBytes @DijkstraEra fromDijkstraData bytes

    context "Script" $ do
        prop "∀(x :: Script). scriptFromBytes (scriptToBytes x) === x" $
            forAll genScript $ \x ->
                scriptFromBytes (scriptToBytes x) === Just x
        prop "∀(x :: Script). digest @Blake2b_224 x === hashScript x" $
            forAll genScript $ \x ->
                unsafeScriptHashFromBytes (digest (Proxy @Blake2b_224) (scriptToBytes x))
                    === hashScript x

        -- Indefinite-length arrays; the ledger would re-encode them with definite lengths.
        let bytes = nonCanonicalNativeScript
        specify "Allegra witness native script keeps its on-chain bytes" $ do
            let script = unsafeDecodeCborAnn @AllegraEra "NativeScript" decCBOR $ fromStrict bytes
            keepsNativeScriptBytes bytes $ fromAllegraScript script
        specify "Mary witness native script keeps its on-chain bytes" $ do
            let script = unsafeDecodeCborAnn @MaryEra "NativeScript" decCBOR $ fromStrict bytes
            keepsNativeScriptBytes bytes $ fromMaryScript script
        specify "Alonzo witness native script keeps its on-chain bytes" $ do
            let script = unsafeDecodeCborAnn @AlonzoEra "NativeScript" decCBOR $ fromStrict bytes
            keepsNativeScriptBytes bytes . fromAlonzoScript $ Ledger.Alonzo.NativeScript script
        specify "Babbage witness native script keeps its on-chain bytes" $ do
            let script = unsafeDecodeCborAnn @BabbageEra "NativeScript" decCBOR $ fromStrict bytes
            keepsNativeScriptBytes bytes . fromBabbageScript $ Ledger.Alonzo.NativeScript script
        specify "Conway witness native script keeps its on-chain bytes" $ do
            let script = unsafeDecodeCborAnn @ConwayEra "NativeScript" decCBOR $ fromStrict bytes
            keepsNativeScriptBytes bytes . fromConwayScript $ Ledger.Alonzo.NativeScript script

        specify "Allegra auxiliary data native script keeps its on-chain bytes" $ do
            let auxData = unsafeDecodeCborAnn @AllegraEra "AuxiliaryData" decCBOR $ fromStrict shelleyMaAuxData
            keepsNativeScriptBytesIn bytes $ scriptFromAllegraAuxiliaryData fromAllegraScript auxData mempty
        specify "Mary auxiliary data native script keeps its on-chain bytes" $ do
            let auxData = unsafeDecodeCborAnn @MaryEra "AuxiliaryData" decCBOR $ fromStrict shelleyMaAuxData
            keepsNativeScriptBytesIn bytes $ scriptFromAllegraAuxiliaryData fromMaryScript auxData mempty
        specify "Alonzo auxiliary data native script keeps its on-chain bytes" $ do
            let auxData = unsafeDecodeCborAnn @AlonzoEra "AuxiliaryData" decCBOR $ fromStrict alonzoAuxData
            keepsNativeScriptBytesIn bytes $ scriptFromAlonzoAuxiliaryData fromAlonzoScript auxData mempty
        specify "Babbage auxiliary data native script keeps its on-chain bytes" $ do
            let auxData = unsafeDecodeCborAnn @BabbageEra "AuxiliaryData" decCBOR $ fromStrict alonzoAuxData
            keepsNativeScriptBytesIn bytes $ scriptFromAlonzoAuxiliaryData identity (fromBabbageMetadata auxData) mempty
        specify "Conway auxiliary data native script keeps its on-chain bytes" $ do
            let auxData = unsafeDecodeCborAnn @ConwayEra "AuxiliaryData" decCBOR $ fromStrict alonzoAuxData
            keepsNativeScriptBytesIn bytes $ scriptFromAlonzoAuxiliaryData fromConwayScript auxData mempty

        specify "Babbage reference native script keeps its on-chain bytes" $ do
            let output = unsafeDecodeCbor @BabbageEra "TxOut" decCBOR $ fromStrict outputWithReferenceScript
            keepsNativeScriptBytesIn bytes $ scriptsFromOutputs [fromBabbageOutput output] mempty
        specify "Conway reference native script keeps its on-chain bytes" $ do
            let output = unsafeDecodeCbor @ConwayEra "TxOut" decCBOR $ fromStrict outputWithReferenceScript
            keepsNativeScriptBytesIn bytes $ scriptsFromOutputs [fromConwayOutput output] mempty

        specify "the ledger's upgradeScript still re-encodes native scripts (when this fails, remove the local copy)" $ do
            let script = unsafeDecodeCborAnn @ConwayEra "NativeScript" decCBOR $ fromStrict bytes
            let upgraded = Ledger.Core.upgradeScript (Ledger.Alonzo.NativeScript script) :: Script
            when (Ledger.Core.originalBytes upgraded == bytes) $ expectationFailure
                "cardano-ledger-dijkstra's upgradeScript now keeps native-script bytes (IntersectMBO/cardano-ledger#6296): delete Kupo.Data.Cardano.NativeScript.upgradeNativeScript and use Cardano.Ledger.Dijkstra.Scripts.upgradeNativeScript"

    context "ScriptHash" $ do
        prop "∀(x :: ScriptHash). scriptHashFromBytes (scriptHashToBytes x) === x" $
            forAll genScriptHash $ \x ->
                scriptHashFromBytes (scriptHashToBytes x) === Just x
        prop "∀(x :: ScriptHash). scriptFromText (scriptToText x) === x" $
            forAll genScriptHash $ \x ->
                scriptHashFromText (scriptHashToText x) === Just x

    context "HeaderHash" $ do
        prop "∀(bs :: ByteString). bs .size 32 ⇒ headerHashFromText (base16 bs) === Just{}" $
            forAll (genBytes 32) $ \bytes ->
                case headerHashFromText (encodeBase16 bytes) of
                    Just{}  -> property True
                    Nothing -> property False

    context "Metadata" $ do
        prop "∀(x :: Metadata). metadataFromText (metadataToText x) === x" $
            forAll genMetadata $ \(_, x) ->
                metadataFromText (metadataToText x) === Just x
        prop "∀(x :: Metadata). metadataFromJson (metadataToJson x) === x" $
            forAll genMetadata $ \(_, x) ->
                let encoded = Json.encodingToLazyByteString (metadataToJson x) in
                let value = Json.decode' encoded in
                case Json.parse metadataFromJson <$> value of
                    Just Json.Success{} ->
                        property True
                    Just (Json.Error hint) ->
                        property False
                            & counterexample ("Encoding: " <> BL8.unpack encoded)
                            & counterexample hint
                    Nothing ->
                        property False
                            & counterexample ("Encoding: " <> BL8.unpack encoded)
                            & counterexample "Malformed JSON encoding."

        -- The plain-map and array forms predate tag 259; all have a non-minimal label.
        let plainMap = ("plain-map", unsafeDecodeBase16 metadataMap)
        let shelleyMa = ("Shelley-MA array", shelleyMaAuxData)
        let alonzo = ("tag 259", alonzoAuxData)
        forM_ [plainMap] $ \(form, bytes) ->
            specify ("Shelley " <> form <> " metadata keeps its on-chain bytes") $ do
                let auxData = unsafeDecodeCborAnn @ShelleyEra "Metadata" decCBOR $ fromStrict bytes
                keepsMetadataBytes bytes $ fromShelleyMetadata auxData
        forM_ [plainMap, shelleyMa] $ \(form, bytes) -> do
            specify ("Allegra " <> form <> " metadata keeps its on-chain bytes") $ do
                let auxData = unsafeDecodeCborAnn @AllegraEra "Metadata" decCBOR $ fromStrict bytes
                keepsMetadataBytes bytes $ fromAllegraMetadata auxData
            specify ("Mary " <> form <> " metadata keeps its on-chain bytes") $ do
                let auxData = unsafeDecodeCborAnn @MaryEra "Metadata" decCBOR $ fromStrict bytes
                keepsMetadataBytes bytes $ fromMaryMetadata auxData
        forM_ [plainMap, shelleyMa, alonzo] $ \(form, bytes) -> do
            specify ("Alonzo " <> form <> " metadata keeps its on-chain bytes") $ do
                let auxData = unsafeDecodeCborAnn @AlonzoEra "Metadata" decCBOR $ fromStrict bytes
                keepsMetadataBytes bytes $ fromAlonzoMetadata auxData
            specify ("Babbage " <> form <> " metadata keeps its on-chain bytes") $ do
                let auxData = unsafeDecodeCborAnn @BabbageEra "Metadata" decCBOR $ fromStrict bytes
                keepsMetadataBytes bytes $ fromBabbageMetadata auxData
            specify ("Conway " <> form <> " metadata keeps its on-chain bytes") $ do
                let auxData = unsafeDecodeCborAnn @ConwayEra "Metadata" decCBOR $ fromStrict bytes
                keepsMetadataBytes bytes $ fromConwayMetadata auxData

    context "MetadataHash" $ do
        prop "∀(x :: MetadataHash). metadataHashFromText (metadataHashToText x) === x" $
            forAll genMetadata $ \(x, _) ->
                metadataHashFromText (metadataHashToText x) === Just x

    context "OutputReference" $ do
        prop "∀(x :: OutputReference). outputRefFromText (outputRefToText x) == Just x" $
            forAll genOutputReference $ \x ->
                case outputReferenceFromText (outputReferenceToText x) of
                    Just{} -> property True
                    Nothing -> property False

    context "PolicyId" $ do
        prop "∀(x :: PolicyId). policyIdFromText (policyIdToText x) == Just x" $
            forAll genPolicyId $ \x ->
                    case policyIdFromText (policyIdToText x) of
                        Just{} -> property True
                        Nothing -> property False

    context "AssetName" $ do
        prop "∀(x :: AssetName). assetNameFromText (assetNameToText x) == Just x" $
            forAll genAssetName $ \(unsafeAssetNameFromBytes -> x) ->
                    case assetNameFromText (assetNameToText x) of
                        Just{} -> property True
                        Nothing -> property False

    context "Address" $ do
        specify "desesialize pointer addresses" $ do
            let addr = "412813b99a80cfb4024374bd0f502959485aa56e0648564ff805f2e51bbcd9819561bddc6614"
            addressFromBytes (unsafeDecodeBase16 addr) `shouldSatisfy` isJust

--
-- Generators
--

genBytes :: Int -> Gen ByteString
genBytes n =
    BS.pack <$> vectorOf n arbitrary

keepsOnChainBytes
    :: forall era. (Era era, HasCallStack)
    => (Ledger.Data era -> BinaryData)
    -> ByteString
    -> Expectation
keepsOnChainBytes convert bytes = do
    let datum = unsafeDecodeCborAnn @era "Data" decCBOR (fromStrict bytes)
    let binaryData = convert datum
    binaryDataToBytes binaryData `shouldBe` bytes
    DB.binaryData (DB.binaryDataToRow (hashBinaryData binaryData) binaryData) `shouldBe` bytes
    hashBinaryData binaryData `shouldBe` Ledger.hashData datum

keepsNativeScriptBytes
    :: HasCallStack
    => ByteString
    -> Script
    -> Expectation
keepsNativeScriptBytes bytes script = do
    let taggedBytes = BS.cons 0 bytes
    scriptToBytes script `shouldBe` taggedBytes
    DB.script (DB.scriptToRow (hashScript script) script) `shouldBe` taggedBytes
    hashScript script `shouldBe` nativeScriptHash bytes
    scriptFromBytes taggedBytes `shouldBe` Just script

keepsNativeScriptBytesIn
    :: HasCallStack
    => ByteString
    -> Map ScriptHash Script
    -> Expectation
keepsNativeScriptBytesIn bytes scripts = do
    Map.keys scripts `shouldBe` [nativeScriptHash bytes]
    traverse_ (keepsNativeScriptBytes bytes) scripts

-- | The on-chain hash: blake2b-224 of the native script tag and the script bytes.
nativeScriptHash :: ByteString -> ScriptHash
nativeScriptHash =
    unsafeScriptHashFromBytes . digest (Proxy @Blake2b_224) . BS.cons 0

-- | Kupo keeps the bytes and the label, and its hash is the auxiliary data hash.
keepsMetadataBytes
    :: HasCallStack
    => ByteString
    -> Metadata
    -> Expectation
keepsMetadataBytes bytes metadata = do
    let auxDataHash = unsafeMetadataHashFromBytes $ digest (Proxy @Blake2b_256) bytes
    metadataToText metadata `shouldBe` encodeBase16 bytes
    hashMetadata metadata `shouldBe` auxDataHash
    metadata `shouldSatisfy` hasMetadataTag 1

--
-- Fixtures
--

-- | An all-of a signature and a time start, with indefinite-length arrays.
nonCanonicalNativeScript :: ByteString
nonCanonicalNativeScript =
    unsafeDecodeBase16 $ "9f01" <> "9f" <> "8200581c" <> keyHash <> "8204182a" <> "ff" <> "ff"

-- | Shelley-MA auxiliary data: an array of 'metadataMap' and 'nonCanonicalNativeScript'.
shelleyMaAuxData :: ByteString
shelleyMaAuxData =
    unsafeDecodeBase16 ("82" <> metadataMap <> "81") <> nonCanonicalNativeScript

-- | Alonzo auxiliary data: tag 259 over 'metadataMap' and 'nonCanonicalNativeScript'.
alonzoAuxData :: ByteString
alonzoAuxData =
    unsafeDecodeBase16 ("d90103a200" <> metadataMap <> "0181") <> nonCanonicalNativeScript

-- | Metadata {1: "abc"}, with the label in a non-minimal encoding.
metadataMap :: Text
metadataMap =
    "a1180163616263"

-- | A Babbage output to an enterprise address with 1 ada and 'nonCanonicalNativeScript' as
-- reference script.
outputWithReferenceScript :: ByteString
outputWithReferenceScript =
    fields <> BS.pack [0x58, fromIntegral $ BS.length taggedScript] <> taggedScript
  where
    fields = unsafeDecodeBase16 $ "a300581d61" <> keyHash <> "011a000f424003d818"
    taggedScript = unsafeDecodeBase16 "8200" <> nonCanonicalNativeScript

keyHash :: Text
keyHash =
    "00112233445566778899aabbccddeeff00112233445566778899aabb"
