-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

{-# LANGUAGE AllowAmbiguousTypes #-}

module Test.Kupo.Data.OgmiosSpec
    ( spec
    ) where

import Kupo.Prelude

import Cardano.Ledger.Alonzo.TxAuxData
    ( AlonzoTxAuxData (..)
    )
import Cardano.Ledger.BaseTypes
    ( strictMaybeToMaybe
    )
import Control.Lens
    ( (%~)
    , (.~)
    )
import Data.Aeson
    ( (.=)
    )
import Data.Aeson.Lens
    ( key
    , nth
    , values
    , _Object
    , _String
    )
import Data.List
    ( (!!)
    )
import Kupo.App.ChainSync.Ogmios
    ( intersectionNotFound
    )
import Kupo.Data.Cardano
    ( BinaryData
    , Block
    , ComparableOutput (..)
    , ComparableScript
    , DatumHash
    , HasTransactionId (..)
    , Input
    , InputIndex
    , IsBlock (..)
    , Metadata
    , MetadataHash
    , Output
    , OutputReference
    , ScriptHash
    , SlotNo (..)
    , Transaction (..)
    , TransactionId
    , UnsupportedSubTransactions (..)
    , hashMetadata
    , scriptToBytes
    , unsafeMetadataHashFromBytes
    , hashScript
    , metadataToText
    , mkMetadata
    , mkOutputReference
    , scriptHashToText
    , toComparableOutput
    , toComparableScript
    , transactionIdFromText
    , unsafeBinaryDataFromBytes
    )
import Kupo.Data.Ogmios
    ( NextBlockResponse (..)
    , PartialBlock (..)
    , PartialTransaction
    , decodeFindIntersectionResponse
    , decodeNextBlockResponse
    )
import Kupo.Data.Pattern
    ( Codecs (..)
    , Match (..)
    , MatchBootstrap (..)
    , Pattern (..)
    , Result (..)
    , matchBlock
    )
import System.Directory
    ( listDirectory
    )
import System.FilePath
    ( (</>)
    )
import Test.Hspec
    ( Expectation
    , Spec
    , SpecWith
    , context
    , expectationFailure
    , it
    , parallel
    , runIO
    , shouldBe
    , shouldContain
    , shouldNotBe
    , shouldSatisfy
    )
import Test.Hspec.QuickCheck
    ( prop
    )
import Test.Kupo.Data.Cardano.Fixture
    ( alonzoAuxData
    , nativeScriptHash
    , keepsMetadataBytes
    , keepsNativeScriptBytesIn
    , keyHash
    , metadataMap
    , nonCanonicalMultiSig
    , nonCanonicalNativeScript
    , shelleyMaAuxData
    )
import Test.QuickCheck
    ( counterexample
    , withNumTests
    )
import Test.QuickCheck.Monadic
    ( assert
    , monadicIO
    , monitor
    , run
    )

import qualified Cardano.Ledger.Dijkstra.Core as Ledger
import qualified Cardano.Ledger.MempoolTx as Ledger
import qualified Data.Aeson as Json
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Json
import qualified Data.ByteString as BS
import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Kupo.Data.PartialBlock as PartialBlock

spec :: Spec
spec = parallel $ context "can decode relevant Ogmios' test vectors" $ do
    context "decodeFindIntersectResponse" $ do
        let dir = "./test/vectors/ogmios/server/test/vectors/FindIntersectionResponse"
        vectors <- runIO (listDirectory dir)
        propVector ((dir </>) <$> vectors) (decodeFindIntersectionResponse $ intersectionNotFound [])

    context "decodeRequestNextResponse" $ do
        let dir = "./test/vectors/ogmios/server/test/vectors/NextBlockResponse"
        vectors <- runIO (listDirectory dir)
        propVector ((dir </>) <$> vectors) decodeNextBlockResponse

    context "decodeRequestNextResponse (extra golden)" $ do
        let dir = "./test/vectors/golden"
        vectors <- runIO (listDirectory dir)
        propVector ((dir </>) <$> vectors) decodeNextBlockResponse

    context "checkSubTransactions" $ do
        it "rejects a Dijkstra block whose transactions Ogmios sends without their bodies" $ do
            let stub = Json.object
                    [ "id" .= txId
                    , "spends" .= ("inputs" :: Text)
                    ]
            withBlock (nextBlock "dijkstra" [stub]) $ \blk ->
                checkSubTransactions blk `shouldSatisfy` \case
                    Left UnverifiableSubTransactions{} -> True
                    _ -> False

        it "accepts a Dijkstra block whose transactions Ogmios serialises in full" $ do
            tx <- goldenTransactionJson
            withBlock (nextBlock "dijkstra" [tx]) $ \blk ->
                checkSubTransactions blk `shouldSatisfy` isRight

        it "accepts a Conway block" $ do
            let tx = Json.object
                    [ "id" .= txId
                    , "spends" .= ("inputs" :: Text)
                    , "inputs" .= ([] :: [Json.Value])
                    , "outputs" .= ([] :: [Json.Value])
                    ]
            withBlock (nextBlock "conway" [tx]) $ \blk ->
                checkSubTransactions blk `shouldSatisfy` isRight

    context "sub-transactions" $ do
        -- With its CBOR, Kupo takes only 'spends' from the JSON of a transaction.
        forM_ [("from its CBOR", identity), ("from its JSON", withoutCbor)] $ \(encoding, encode) -> do
            it ("reads a Dijkstra transaction and its sub-transactions as the node-to-client path does, " <> encoding) $ do
                transactionJson <- encode <$> goldenTransactionJson
                tx <- goldenTransaction
                withBlock (nextBlock "dijkstra" [transactionJson]) $ \blk -> do
                    let views = foldBlock (\_ -> (:) . viewTransaction @PartialBlock) [] blk
                    views `shouldBe` [viewTransaction @Block (TransactionDijkstra tx)]
                    (fmap viewId . viewApplied <$> views) `shouldBe` [goldenSubTransactionIds]
                    (fmap (fmap fst . viewProduced) . viewApplied <$> views) `shouldBe`
                        [ [ [ mkOutputReference sub0 0 ]
                          , [ mkOutputReference sub1 0, mkOutputReference sub1 1 ]
                          ]
                        ]

            it ("matches the outputs and spends of sub-transactions under their top-level transaction, " <> encoding) $ do
                transactionJson <- encode <$> goldenTransactionJson
                withBlock (nextBlock "dijkstra" [transactionJson]) $ \blk -> do
                    let Match{consumed, produced} = matchBlock codecs matchAll blk
                    [ (outputReference, subTransactionOf) | Result{outputReference, subTransactionOf} <- produced ]
                        `shouldBe`
                        [ ((mkOutputReference sub0 0, 0), Just (goldenTransactionId, 0))
                        , ((mkOutputReference sub1 0, 0), Just (goldenTransactionId, 1))
                        , ((mkOutputReference sub1 1, 0), Just (goldenTransactionId, 1))
                        , ((mkOutputReference goldenTransactionId 0, 0), Nothing)
                        , ((mkOutputReference goldenTransactionId 1, 0), Nothing)
                        , ((mkOutputReference goldenTransactionId 2, 0), Nothing)
                        ]
                    Map.keys consumed `shouldBe` sort
                        [ (goldenTransactionId, Nothing, SlotNo 42)
                        , (sub0, Just goldenTransactionId, SlotNo 42)
                        , (sub1, Just goldenTransactionId, SlotNo 42)
                        ]

            -- From its CBOR, which has no validity flag in Dijkstra, the validity comes from 'spends'.
            it ("discards the sub-transactions of a phase-2 invalid transaction, but keeps their witnesses, " <> encoding) $ do
                transactionJson <- encode <$> goldenTransactionJson
                tx <- goldenTransaction
                let invalidJson = transactionJson & key "spends" . _String .~ "collaterals"
                let invalid = tx & Ledger.isPhase2ValidTxL .~ Ledger.Phase2Invalid
                withBlock (nextBlock "dijkstra" [invalidJson]) $ \blk -> do
                    let views = foldBlock (\_ -> (:) . viewTransaction @PartialBlock) [] blk
                    views `shouldBe` [viewTransaction @Block (TransactionDijkstra invalid)]
                    (viewApplied <$> views) `shouldBe` [[]]
                    (fmap viewId . viewDiscarded <$> views) `shouldBe` [goldenSubTransactionIds]
                    let Match{consumed, produced} = matchBlock codecs matchAll blk
                    -- The collateral return, indexed after the three outputs.
                    [ (outputReference, subTransactionOf) | Result{outputReference, subTransactionOf} <- produced ]
                        `shouldBe` [((mkOutputReference goldenTransactionId 3, 0), Nothing)]
                    consumed `shouldBe` fromList
                        [ ( (goldenTransactionId, Nothing, SlotNo 42)
                          , [(MatchOutputReference goldenCollateral, 0, Nothing)]
                          )
                        ]

        it "collects the reference scripts in the outputs of sub-transactions, applied or discarded" $ do
            transactionJson <- withoutCbor <$> goldenTransactionJson
            let withScript = transactionJson
                    & key "subTransactions" . nth 0 . key "outputs" . nth 0 . _Object
                        %~ KeyMap.insert "script" scriptGuard
            forM_ ["inputs", "collaterals" :: Text] $ \spends ->
                withBlock (nextBlock "dijkstra" [withScript & key "spends" . _String .~ spends]) $ \blk -> do
                    -- With no pattern, no output matches, so only the witnesses can yield the script.
                    let Match{scripts} = matchBlock codecs mempty blk
                    sort scripts `shouldBe`
                        sort (scriptGuardHash : goldenScriptHash : goldenSubTransactionScriptHashes)

    context "a devnet transaction with reference scripts in its output and its sub-transaction's output" $ do
        let cases =
                [ ("valid", "inputs", Ledger.Phase2Valid)
                , ("phase-2 invalid", "collaterals", Ledger.Phase2Invalid)
                ]
        forM_ cases $ \(validity, spends, isPhase2Valid) -> do
            -- The block through Ogmios, its views, and the view of the transaction through the node.
            let withViews check = do
                    transactionJson <- devnetTransactionJson
                    tx <- devnetTransaction
                    let json = transactionJson & key "spends" . _String .~ spends
                    let nodeView = viewTransaction @Block (TransactionDijkstra $ tx & Ledger.isPhase2ValidTxL .~ isPhase2Valid)
                    withBlock (nextBlock "dijkstra" [json]) $ \blk ->
                        check blk (foldBlock (\_ -> (:) . viewTransaction @PartialBlock) [] blk) nodeView

            it ("reads its sub-transaction as the node-to-client path does, when " <> validity) $
                withViews $ \_ views nodeView -> do
                    (viewScriptHashes <$> subTransactionViews views) `shouldBe` [[devnetSubTransactionScriptHash]]
                    subTransactionViews views `shouldBe` subTransactionViews [nodeView]

            it ("reads it as the node-to-client path does, when " <> validity) $
                withViews $ \blk views nodeView -> do
                    (viewScriptHashes <$> views) `shouldBe` [[devnetSpentScriptHash, devnetScriptHash]]
                    views `shouldBe` [nodeView]
                    -- With no pattern, no output matches, so only the witnesses can yield the scripts.
                    let Match{scripts} = matchBlock codecs mempty blk
                    sort scripts `shouldBe` [devnetSpentScriptHash, devnetScriptHash, devnetSubTransactionScriptHash]

    context "native scripts with a guard clause" $ do
        it "decodes them from their CBOR" $ do
            let tx = transactionWithScript scriptGuardHash $ Json.object
                    [ "language" .= ("native" :: Text)
                    , "json" .= guardClause []
                    , "cbor" .= scriptGuardCbor
                    ]
            withBlock (nextBlock "dijkstra" [tx]) $ \blk ->
                witnessedScriptHashes blk `shouldBe` [(scriptGuardHash, scriptGuardHash)]

        it "decodes a key guard from its JSON origin" $ do
            let tx = transactionWithScript keyGuardHash $ Json.object
                    [ "language" .= ("native" :: Text)
                    , "json" .= guardClause ["origin" .= ("verificationKey" :: Text)]
                    ]
            withBlock (nextBlock "dijkstra" [tx]) $ \blk ->
                witnessedScriptHashes blk `shouldBe` [(keyGuardHash, keyGuardHash)]

        it "decodes a script guard from its JSON origin" $ do
            let tx = transactionWithScript scriptGuardHash $ Json.object
                    [ "language" .= ("native" :: Text)
                    , "json" .= guardClause ["origin" .= ("script" :: Text)]
                    ]
            withBlock (nextBlock "dijkstra" [tx]) $ \blk ->
                witnessedScriptHashes blk `shouldBe` [(scriptGuardHash, scriptGuardHash)]

        it "refuses them without their CBOR or origin" $ do
            let tx = transactionWithScript scriptGuardHash $ Json.object
                    [ "language" .= ("native" :: Text)
                    , "json" .= guardClause []
                    ]
            void (Json.parseEither decodeNextBlockResponse (nextBlock "dijkstra" [tx]))
                `shouldSatisfy` isLeft

    context "reference scripts of top-level transactions" $ do
        it "collects those in the outputs, valid or not, but not the one in the collateral return" $ do
            transactionJson <- withoutCbor <$> goldenTransactionJson
            let withScripts = transactionJson
                    & key "outputs" . nth 0 . _Object %~ KeyMap.insert "script" scriptGuard
                    & key "collateralReturn" . _Object %~ KeyMap.insert "script" keyGuard
            forM_ ["inputs", "collaterals" :: Text] $ \spends ->
                withBlock (nextBlock "dijkstra" [withScripts & key "spends" . _String .~ spends]) $ \blk ->
                    witnessedScriptHashes blk `shouldBe`
                        [ (goldenScriptHash, goldenScriptHash)
                        , (scriptGuardHash, scriptGuardHash)
                        ]

    context "transactions with their CBOR" $ do
        it "reads the golden transaction from its CBOR as from its JSON, but for the bytes of its metadata" $ do
            transactionJson <- goldenTransactionJson
            forM_ ["inputs", "collaterals" :: Text] $ \spends -> do
                let json = transactionJson & key "spends" . _String .~ spends
                withBlock (nextBlock "dijkstra" [json]) $ \fromCbor ->
                    withBlock (nextBlock "dijkstra" [withoutCbor json]) $ \fromJson -> do
                        viewBlock fromCbor `shouldBe` viewBlock fromJson
                        (withMetadataLabelsOnly <$> blockBody fromCbor)
                            `shouldBe` (withMetadataLabelsOnly <$> blockBody fromJson)

        it "keeps the on-chain bytes of the metadata of a sub-transaction, which hash to its auxiliary data hash" $ do
            transactionJson <- goldenTransactionJson
            tx <- goldenTransaction
            let auxDataHashes =
                    [ strictMaybeToMaybe $ sub ^. Ledger.bodyTxL . Ledger.auxDataHashTxBodyL
                    | sub <- toList (tx ^. Ledger.bodyTxL . Ledger.subTransactionsTxBodyL)
                    ]
            withBlock (nextBlock "dijkstra" [transactionJson]) $ \blk -> do
                let subTransactionMetadata = userDefinedMetadata @PartialBlock
                        <$> concatMap (subTransactions @PartialBlock) (blockBody blk)
                (fmap (Ledger.TxAuxDataHash . fst) <$> subTransactionMetadata) `shouldBe` auxDataHashes
                (fmap (Ledger.TxAuxDataHash . hashMetadata . snd) <$> subTransactionMetadata) `shouldBe` auxDataHashes
                (isJust <$> subTransactionMetadata) `shouldBe` [False, True]

        forM_ handBuiltTransactions $ \HandBuiltTransaction{description, eraName, cbor, witnessScript, auxiliaryData} ->
            it ("keeps the on-chain bytes of metadata and witness scripts, whatever the JSON says: " <> description) $
                withBlock (nextBlock eraName [withConflictingJson cbor]) $ \blk -> do
                    hasRebuiltBytes blk `shouldBe` False
                    length (blockBody blk) `shouldBe` 1
                    forM_ (blockBody blk) $ \tx -> do
                        -- The conflicting JSON has no inputs, no outputs and another id.
                        length (spentInputs @PartialBlock tx) `shouldBe` 1
                        length (mapMaybeOutputs @PartialBlock (\ref _ _ -> Just ref) tx) `shouldBe` 1
                        getTransactionId tx `shouldNotBe` transactionIdFromHex txId
                        (metadataToText . snd <$> userDefinedMetadata @PartialBlock tx)
                            `shouldBe` Just (encodeBase16 auxiliaryData)
                        traverse_ (keepsMetadataBytes auxiliaryData . snd) (userDefinedMetadata @PartialBlock tx)
                        keepsNativeScriptBytesIn witnessScript (witnessedScripts @PartialBlock tx)

        it "keeps the on-chain bytes of a Shelley witness script when following a node too" $ do
            let tx = Ledger.unwrapMempoolTx . unsafeDecodeCborAnn @ShelleyEra "Tx" decCBOR . fromStrict $
                    transaction shelleyBody (scriptWitnesses nonCanonicalMultiSig) (unsafeDecodeBase16 metadataMap)
            keepsNativeScriptBytesIn nonCanonicalMultiSig (witnessedScripts @Block (TransactionShelley tx))

        it "reads the collateral return and redeemers of a phase-2 invalid transaction as its JSON says" $
            withBlock (nextBlock "conway" [invalidTransactionJson True]) $ \fromCbor ->
                withBlock (nextBlock "conway" [invalidTransactionJson False]) $ \fromJson -> do
                    viewBlock fromCbor `shouldBe` viewBlock fromJson
                    -- The collateral return, indexed after the two outputs.
                    (fmap fst . viewProduced <$> viewBlock fromCbor)
                        `shouldBe` [[mkOutputReference invalidTransactionId 2]]
                    (fmap (\(ix, _, redeemer) -> (ix, redeemer)) . viewSpent <$> viewBlock fromCbor)
                        `shouldBe` [[(0, Just $ unsafeBinaryDataFromBytes "\x01"), (1, Nothing)]]

        it "reads a transaction from its JSON when its CBOR has trailing bytes" $ do
            transactionJson <- goldenTransactionJson
            let cbor = transactionJson ^?! key "cbor" . _String
            fromJsonOnFailure <- decodeAs "dijkstra" (transactionJson & key "cbor" . _String .~ cbor <> "00")
            fromJson <- decodeAs "dijkstra" (withoutCbor transactionJson)
            hasRebuiltBytes fromJsonOnFailure `shouldBe` True
            blockBody fromJsonOnFailure `shouldBe` blockBody fromJson

        it "reads a transaction from its JSON when its CBOR is that of a later era" $ do
            transactionJson <- goldenTransactionJson
            let conway = validTransaction transactionBody (scriptWitnesses nonCanonicalNativeScript) (unsafeDecodeBase16 metadataMap)
            fromJsonOnFailure <- decodeAs "shelley" (transactionJson & key "cbor" . _String .~ encodeBase16 conway)
            fromJson <- decodeAs "shelley" (withoutCbor transactionJson)
            hasRebuiltBytes fromJsonOnFailure `shouldBe` True
            blockBody fromJsonOnFailure `shouldBe` blockBody fromJson

        it "reads a transaction from its JSON when its CBOR is not a string" $ do
            transactionJson <- goldenTransactionJson
            fromJsonOnFailure <- decodeAs "dijkstra" (transactionJson & _Object %~ KeyMap.insert "cbor" (Json.Number 42))
            fromJson <- decodeAs "dijkstra" (withoutCbor transactionJson)
            hasRebuiltBytes fromJsonOnFailure `shouldBe` True
            blockBody fromJsonOnFailure `shouldBe` blockBody fromJson

        forM_ [("with", identity), ("without", withoutCbor)] $ \(encoding, encode) ->
            it ("rejects an unrecognized input source, " <> encoding <> " CBOR") $ do
                transactionJson <- goldenTransactionJson
                let json = encode (transactionJson & key "spends" . _String .~ "mempool")
                case Json.parse decodeNextBlockResponse (nextBlock "dijkstra" [json]) of
                    Json.Error err -> err `shouldContain` "unrecognized input source"
                    Json.Success{} -> expectationFailure "expected a decoding failure"

        -- Not a transaction, and not base16.
        forM_ ["00", "zz"] $ \undecodableCbor ->
            it ("reads a transaction from its JSON when its CBOR does not decode: " <> toString undecodableCbor) $ do
                transactionJson <- goldenTransactionJson
                let undecodable = transactionJson & key "cbor" . _String .~ undecodableCbor
                withBlock (nextBlock "dijkstra" [undecodable]) $ \fromJsonOnFailure ->
                    withBlock (nextBlock "dijkstra" [withoutCbor transactionJson]) $ \fromJson -> do
                        hasRebuiltBytes fromJsonOnFailure `shouldBe` True
                        blockBody fromJsonOnFailure `shouldBe` blockBody fromJson

    context "devnet blocks, as Ogmios serialises them with and without transaction CBOR" $
        forM_ devnetBlocks $ \DevnetBlock{blockName, expectedMetadata, expectedSubMetadata, expectedScripts} -> do
            let readBlock hasCbor = readTransactionJson $
                    "./test/vectors/devnet/NextBlock_" <> blockName <> (if hasCbor then ".with-cbor.json" else ".without-cbor.json")

            it (blockName <> ": keeps the on-chain bytes of metadata and native scripts") $ do
                json <- readBlock True
                withBlock json $ \blk -> do
                    hasRebuiltBytes blk `shouldBe` False
                    let txs = blockBody blk
                    let metadataOf = mapMaybe (userDefinedMetadata @PartialBlock)
                    let hashesAndBytes = fmap $ \(h, m) -> (h, metadataToText m)
                    let expected = fmap $ \(h, bytes) -> (unsafeMetadataHashFromBytes (unsafeDecodeBase16 h), bytes)
                    hashesAndBytes (metadataOf txs) `shouldBe` expected expectedMetadata
                    hashesAndBytes (metadataOf (concatMap (subTransactions @PartialBlock) txs))
                        `shouldBe` expected expectedSubMetadata
                    -- The bytes hash to the hash on chain, which is also the key.
                    forM_ (metadataOf txs <> metadataOf (concatMap (subTransactions @PartialBlock) txs)) $ \(h, m) -> do
                        hashMetadata m `shouldBe` h
                        h `shouldBe` unsafeMetadataHashFromBytes (digest (Proxy @Blake2b_256) (unsafeDecodeBase16 (metadataToText m)))
                    let scriptsOf = Map.fromList
                            [ (scriptHashToText h, encodeBase16 (scriptToBytes script))
                            | tx <- txs
                            , (h, script) <- Map.toList (witnessedScripts @PartialBlock tx)
                            ]
                    scriptsOf `shouldBe` Map.fromList [ (h, "00" <> bytes) | (h, bytes) <- expectedScripts ]
                    forM_ expectedScripts $ \(h, bytes) ->
                        scriptHashToText (nativeScriptHash (unsafeDecodeBase16 bytes)) `shouldBe` h

            it (blockName <> ": reads as from its JSON, but for those bytes") $ do
                withCbor <- readBlock True
                withoutCbor' <- readBlock False
                fromCbor <- decodeResponse withCbor
                fromJson <- decodeResponse withoutCbor'
                blockPoint fromCbor `shouldBe` blockPoint fromJson
                (comparable <$> blockBody fromCbor) `shouldBe` (comparable <$> blockBody fromJson)
                let scriptCount blk = sum (Map.size . witnessedScripts @PartialBlock <$> blockBody blk)
                scriptCount fromCbor `shouldBe` scriptCount fromJson
                hasRebuiltBytes fromCbor `shouldBe` False
                hasRebuiltBytes fromJson `shouldBe` True

    context "bytes rebuilt from JSON" $ do
        it "flags none when the transactions come with their CBOR" $ do
            transactionJson <- goldenTransactionJson
            withBlock (nextBlock "dijkstra" [transactionJson]) $ \blk ->
                hasRebuiltBytes blk `shouldBe` False

        it "flags metadata read from JSON" $ do
            transactionJson <- withoutCbor <$> goldenTransactionJson
            withBlock (nextBlock "dijkstra" [transactionJson]) $ \blk ->
                hasRebuiltBytes blk `shouldBe` True

        it "flags none when only native scripts with their CBOR come from JSON" $ do
            transactionJson <- withoutMetadata . withoutCbor <$> goldenTransactionJson
            withBlock (nextBlock "dijkstra" [transactionJson]) $ \blk ->
                hasRebuiltBytes blk `shouldBe` False

        it "flags native scripts without their CBOR, wherever the transaction carries them" $ do
            transactionJson <- withoutMetadata . withoutCbor <$> goldenTransactionJson
            let places =
                    [ key "scripts" . _Object %~ KeyMap.insert (Key.fromText keyGuardHash) keyGuard
                    , key "outputs" . nth 0 . _Object %~ KeyMap.insert "script" keyGuard
                    , key "collateralReturn" . _Object %~ KeyMap.insert "script" keyGuard
                    , key "subTransactions" . nth 0 . key "outputs" . nth 0 . _Object %~ KeyMap.insert "script" keyGuard
                    ]
            forM_ places $ \withKeyGuard ->
                withBlock (nextBlock "dijkstra" [withKeyGuard transactionJson]) $ \blk ->
                    hasRebuiltBytes blk `shouldBe` True

        it "flags native scripts whose CBOR does not decode, and reads them from their JSON" $ do
            transactionJson <- withoutMetadata . withoutCbor <$> goldenTransactionJson
            let undecodableKeyGuard = keyGuard & _Object %~ KeyMap.insert "cbor" (Json.String "zz")
                withScript = key "scripts" . _Object %~ KeyMap.insert (Key.fromText keyGuardHash) undecodableKeyGuard
            withBlock (nextBlock "dijkstra" [withScript transactionJson]) $ \blk -> do
                hasRebuiltBytes blk `shouldBe` True
                witnessedScriptHashes blk `shouldContain` [(keyGuardHash, keyGuardHash)]

--
-- Helpers
--

withBlock :: Json.Value -> (PartialBlock -> Expectation) -> Expectation
withBlock value check =
    case Json.parse decodeNextBlockResponse value of
        Json.Success (RollForward _ blk) -> check blk
        Json.Success _ -> expectationFailure "expected a roll forward"
        Json.Error str -> expectationFailure str

nextBlock :: Text -> [Json.Value] -> Json.Value
nextBlock era txs = Json.object
    [ "result" .= Json.object
        [ "direction" .= ("forward" :: Text)
        , "tip" .= point
        , "block" .= Json.object
            [ "type" .= ("praos" :: Text)
            , "era" .= era
            , "id" .= blockId
            , "height" .= (1 :: Int)
            , "slot" .= (42 :: Int)
            , "transactions" .= txs
            ]
        ]
    ]
  where
    point = Json.object
        [ "id" .= blockId
        , "height" .= (1 :: Int)
        , "slot" .= (42 :: Int)
        ]

-- | What Kupo reads from a transaction through 'IsBlock', and from its sub-transactions.
data TransactionView = TransactionView
    { viewId :: !TransactionId
    , viewSpent :: ![(InputIndex, Input, Maybe BinaryData)]
    , viewProduced :: ![(OutputReference, ComparableOutput)]
    , viewDatums :: !(Map DatumHash BinaryData)
    , viewScripts :: !(Map ScriptHash ComparableScript)
    , viewMetadataHash :: !(Maybe MetadataHash)
    , viewApplied :: ![TransactionView]
    , viewDiscarded :: ![TransactionView]
    } deriving (Eq, Show)

viewTransaction
    :: forall block. IsBlock block
    => BlockBody block
    -> TransactionView
viewTransaction tx = TransactionView
    { viewId =
        getTransactionId tx
    , viewSpent =
        [ (ix, input, spendRedeemer @block tx ix)
        | (ix, input) <- zip [0 ..] (toList (spentInputs @block tx))
        ]
    , viewProduced =
        mapMaybeOutputs @block (\ref output _ -> Just (ref, toComparableOutput output)) tx
    , viewDatums =
        witnessedDatums @block tx
    , viewScripts =
        toComparableScript <$> witnessedScripts @block tx
    , viewMetadataHash =
        fst <$> userDefinedMetadata @block tx
    , viewApplied =
        viewTransaction @block <$> subTransactions @block tx
    , viewDiscarded =
        viewTransaction @block <$> discardedSubTransactions @block tx
    }

-- | The views of the transactions of a block.
viewBlock :: PartialBlock -> [TransactionView]
viewBlock =
    foldBlock (\_ -> (:) . viewTransaction @PartialBlock) []

-- | The views of the applied and discarded sub-transactions of the given transactions.
subTransactionViews :: [TransactionView] -> [TransactionView]
subTransactionViews =
    concatMap (viewApplied <> viewDiscarded)

viewScriptHashes :: TransactionView -> [Text]
viewScriptHashes =
    fmap scriptHashToText . Map.keys . viewScripts

-- | The witnessed scripts of a block, with their key and their own hash.
witnessedScriptHashes :: PartialBlock -> [(Text, Text)]
witnessedScriptHashes =
    fmap (\(scriptHash, script) -> (scriptHashToText scriptHash, scriptHashToText (hashScript script)))
        . foldBlock (\_ -> (<>) . Map.toList . witnessedScripts @PartialBlock) []

-- | A transaction, and its sub-transactions, with metadata encoded afresh from its labels, so
-- that metadata rebuilt from JSON compares equal to its on-chain bytes.
withMetadataLabelsOnly :: PartialTransaction -> PartialTransaction
withMetadataLabelsOnly tx = tx
    { PartialBlock.metadata = second (mkMetadata . labels) <$> PartialBlock.metadata tx
    , PartialBlock.appliedSubTransactions = withMetadataLabelsOnly <$> PartialBlock.appliedSubTransactions tx
    , PartialBlock.unappliedSubTransactions = withMetadataLabelsOnly <$> PartialBlock.unappliedSubTransactions tx
    }
  where
    labels (AlonzoTxAuxData xs _ _) = xs

-- | An output without its script, whose bytes and hash differ between the CBOR and the JSON.
withoutScriptBytes :: Output -> ComparableOutput
withoutScriptBytes out =
    (toComparableOutput out) { comparableOutputScript = Nothing }

-- | What a transaction holds besides the bytes of its scripts, whose hashes differ between
-- the CBOR and the JSON of a block, and the bytes of its metadata.
comparable :: PartialTransaction -> ComparableTransaction
comparable tx = ComparableTransaction
    ( PartialBlock.id tx
    , PartialBlock.inputs tx
    , second withoutScriptBytes <$> PartialBlock.outputs tx
    , PartialBlock.datums tx
    , PartialBlock.spendRedeemers tx
    , PartialBlock.metadata (withMetadataLabelsOnly tx)
    , comparable <$> PartialBlock.appliedSubTransactions tx
    , comparable <$> PartialBlock.unappliedSubTransactions tx
    )

newtype ComparableTransaction = ComparableTransaction
    ( TransactionId
    , [Input]
    , [(OutputReference, ComparableOutput)]
    , Map DatumHash BinaryData
    , Map InputIndex BinaryData
    , Maybe (MetadataHash, Metadata)
    , [ComparableTransaction]
    , [ComparableTransaction]
    ) deriving (Eq, Show)

decodeAs :: Text -> Json.Value -> IO PartialBlock
decodeAs era json =
    decodeResponse (nextBlock era [json])

decodeResponse :: Json.Value -> IO PartialBlock
decodeResponse json =
    case Json.parse decodeNextBlockResponse json of
        Json.Success (RollForward _ blk) -> pure blk
        Json.Success _ -> error "expected a roll forward"
        Json.Error err -> error (toText err)

withoutCbor :: Json.Value -> Json.Value
withoutCbor =
    _Object %~ KeyMap.delete "cbor"

-- | A transaction, and its sub-transactions, without metadata.
withoutMetadata :: Json.Value -> Json.Value
withoutMetadata =
    (_Object %~ KeyMap.delete "metadata")
        . (key "subTransactions" . values . _Object %~ KeyMap.delete "metadata")

matchAll :: Set Pattern
matchAll =
    fromList [MatchAny IncludingBootstrap]

codecs :: Codecs Result () Text ()
codecs = Codecs
    { toResult = identity
    , toBinaryData = \_ _ -> ()
    , toScript = const . scriptHashToText
    , toPolicy = \_ _ -> ()
    }

propVector
    :: [FilePath]
    -> (Json.Value -> Json.Parser a)
    -> SpecWith ()
propVector vectors decoder = do
    prop "decode test vectors" $ withNumTests 1 $ monadicIO $ do
        forM_ [0 .. (length vectors) - 1] (\i -> shouldDecode (vectors !! i))
  where
    shouldDecode vector = do
        let errDecode = "Failed to decode JSON"
        value <- maybe (fail errDecode) pure =<< run (Json.decodeFileStrict vector)
        case Json.parse decoder value of
            Json.Error str -> do
                monitor $ counterexample (decodeUtf8 (Json.encode value))
                monitor $ counterexample str
                assert False
            Json.Success{} -> do
                assert True

--
-- Fixtures
--

txId :: Text
txId = Text.replicate 64 "a"

blockId :: Text
blockId = Text.replicate 64 "b"

-- | A Dijkstra transaction with two sub-transactions, from Ogmios' golden tests.
goldenTransactionJson :: IO Json.Value
goldenTransactionJson =
    readTransactionJson (goldenDir </> "Transaction_Dijkstra_1.json")

-- | The same transaction, from its CBOR.
goldenTransaction :: IO (Ledger.Tx Ledger.TopTx DijkstraEra)
goldenTransaction =
    readTransaction (goldenDir </> "Transaction_Dijkstra_1.cbor.hex")

goldenDir :: FilePath
goldenDir =
    "./test/vectors/ogmios/server/test/golden"

-- | A valid Dijkstra transaction from a devnet, as Ogmios serialises it with its default flags.
-- Its output carries 'devnetScriptHash', and the output of its sub-transaction 'devnetSubTransactionScriptHash'.
devnetTransactionJson :: IO Json.Value
devnetTransactionJson =
    readTransactionJson "./test/vectors/devnet/Transaction_Dijkstra_ReferenceScripts.json"

-- | The same transaction, from its CBOR.
devnetTransaction :: IO (Ledger.Tx Ledger.TopTx DijkstraEra)
devnetTransaction =
    readTransaction "./test/vectors/devnet/Transaction_Dijkstra_ReferenceScripts.cbor.hex"

-- | The always-succeeds Plutus V2 script that the devnet transaction spends from.
devnetSpentScriptHash :: Text
devnetSpentScriptHash =
    "3a888d65f16790950a72daee1f63aa05add6d268434107cfa5b67712"

-- | The reference script in the output of the devnet transaction.
devnetScriptHash :: Text
devnetScriptHash =
    "a6f9044afb328723dd74df90ee547ea1c263f2e633d4eb20adda4280"

-- | The reference script in the output of the sub-transaction of the devnet transaction.
devnetSubTransactionScriptHash :: Text
devnetSubTransactionScriptHash =
    "d4202bcf1fbbc2df42ebcdc0b96da627023b0ebe4b7ff049aad08726"

goldenTransactionId :: TransactionId
goldenTransactionId =
    transactionIdFromHex "dd06f8c4006fc58269f8ad83e125308967960bd25ee1a55b8a1b5e94d98952da"

goldenSubTransactionIds :: [TransactionId]
goldenSubTransactionIds =
    [sub0, sub1]

sub0 :: TransactionId
sub0 =
    transactionIdFromHex "ccaef55f659113c69776852b314e0dd45577f49de1bd5ff16b5deac2b09f4672"

sub1 :: TransactionId
sub1 =
    transactionIdFromHex "03d34728298e26cf5c20a7a4159901abb391116b7c9dc86eb6665afec0a59f83"

-- | The script in the witnesses of the golden transaction.
goldenScriptHash :: Text
goldenScriptHash =
    "321774d24c1bef66756513b1e39a8102433bc31aff448f84e074cb7a"

-- | The scripts in the witnesses of its second sub-transaction.
goldenSubTransactionScriptHashes :: [Text]
goldenSubTransactionScriptHashes =
    [ "31a78786b5989dc6fd2d4ab15b297069e94106ecacceb8eb29e1b681"
    , "c255d058679e8fe03c283dcda86e6a3f04a99b8ed4acf97bd62a8130"
    ]

goldenCollateral :: OutputReference
goldenCollateral =
    mkOutputReference
        (transactionIdFromHex "9b766aeeac195e946a70dd0785c80e585fdcee364aae5fed55ee2f7f5f337a20")
        0

transactionIdFromHex :: Text -> TransactionId
transactionIdFromHex hex =
    fromMaybe (error $ "invalid transaction id: " <> hex) (transactionIdFromText hex)

transactionWithScript :: Text -> Json.Value -> Json.Value
transactionWithScript scriptHash script = Json.object
    [ "id" .= txId
    , "spends" .= ("inputs" :: Text)
    , "inputs" .= ([] :: [Json.Value])
    , "scripts" .= Json.object [ Key.fromText scriptHash .= script ]
    ]

-- | A guard clause on the hash 11...11, with extra fields such as its 'origin'.
guardClause :: [Json.Pair] -> Json.Value
guardClause extra = Json.object $
    [ "clause" .= ("guard" :: Text)
    , "from" .= Text.replicate 28 "11"
    ]
    <> extra

-- | The guard clause on the script hash 11...11.
scriptGuardCbor :: Text
scriptGuardCbor =
    "82068201581c" <> Text.replicate 28 "11"

scriptGuardHash :: Text
scriptGuardHash =
    "b9114d0c8fcf4610e179afba560689b160b29a062643772105feb6e7"

-- | The guard clause on the script hash 11...11, as a reference script.
scriptGuard :: Json.Value
scriptGuard = Json.object
    [ "language" .= ("native" :: Text)
    , "json" .= guardClause []
    , "cbor" .= scriptGuardCbor
    ]

-- | The hash of the guard clause on the key hash 11...11.
keyGuardHash :: Text
keyGuardHash =
    "7c11fec0e82c325085e055b9d3e829f12d1bcb41c3e2dd6dec8e8f54"

-- | The guard clause on the key hash 11...11, as a reference script.
keyGuard :: Json.Value
keyGuard = Json.object
    [ "language" .= ("native" :: Text)
    , "json" .= guardClause ["origin" .= ("verificationKey" :: Text)]
    ]

-- | A block from a devnet, with and without the CBOR of its transactions, and what its
-- transactions carry on chain: the hash and bytes of their metadata and of their sub-transactions',
-- and the hash and bytes of their native scripts.
data DevnetBlock = DevnetBlock
    { blockName :: String
    , expectedMetadata :: [(Text, Text)]
    , expectedSubMetadata :: [(Text, Text)]
    , expectedScripts :: [(Text, Text)]
    }

-- | Blocks of two transactions per era, the second spending the first: plain-map metadata, then
-- array-form metadata, a witness script of indefinite length and a reference script whose
-- integer is not minimal. In Dijkstra, a block with an indefinite-length map in the metadata of
-- a transaction, and plain-map metadata in its sub-transaction.
devnetBlocks :: [DevnetBlock]
devnetBlocks =
    [ DevnetBlock
        { blockName = "Conway_Tx1"
        , expectedMetadata = [("a194f63d9c758a9ed692a4f69f8cc4f95028acedbb5cab4de1e1d6b1b62aff94", "a21903e972706c61696e206d6170206d657461646174611903eaa26161016162820102")]
        , expectedSubMetadata = []
        , expectedScripts = []
        }
    , DevnetBlock
        { blockName = "Conway_Tx2"
        , expectedMetadata = [("685f94f0968589a59fdec8de70d3ddeeda0759869c64197dc417f807b5e2d0f5", "82a21907d173617272617920666f726d206d657461646174611907d28201a1616b617680")]
        , expectedSubMetadata = []
        , expectedScripts =
            [ ("c1205ea013eea31abb62e68cbb78c9ea889b59194405ea6de309fcd6", "9f00581c5162f5d2009837ae869f2091cda0952ba5729d445ac6f58f7a33d632ff")
            , ("2bb85df90f7d03a9a7cc0c807aef3b5c3354d69ad3bc01d03416462a", "821800581c5162f5d2009837ae869f2091cda0952ba5729d445ac6f58f7a33d632")
            ]
        }
    , DevnetBlock
        { blockName = "Dijkstra_Tx1"
        , expectedMetadata = [("a194f63d9c758a9ed692a4f69f8cc4f95028acedbb5cab4de1e1d6b1b62aff94", "a21903e972706c61696e206d6170206d657461646174611903eaa26161016162820102")]
        , expectedSubMetadata = []
        , expectedScripts = []
        }
    , DevnetBlock
        { blockName = "Dijkstra_Tx2"
        , expectedMetadata = [("685f94f0968589a59fdec8de70d3ddeeda0759869c64197dc417f807b5e2d0f5", "82a21907d173617272617920666f726d206d657461646174611907d28201a1616b617680")]
        , expectedSubMetadata = []
        , expectedScripts =
            [ ("7c529433cf7b86fa1cdfa82959061b9c0e79c3090155e5e603c54cdf", "9f00581c4ab9566c52b1b59bbe15e601b1a1b4360c7395893c925951e2a2c7eeff")
            , ("093c88f0a3f8e46e57197efb64046c6aeb8fadaeef2eae407cf832e6", "821800581c4ab9566c52b1b59bbe15e601b1a1b4360c7395893c925951e2a2c7ee")
            ]
        }
    , DevnetBlock
        { blockName = "Dijkstra_Parent"
        , expectedMetadata = [("55f39a7f6d69ab1130440fc3393cae5e24f930fe18d9253664bc6045fba0e861", "bf190fa1781f706172656e74206d657461646174612c20696e646566696e697465206d6170ff")]
        , expectedSubMetadata = [("fbec840e17b80278c98388856f6ef64b6418660be1197d9664a10169232b94a9", "a1190bb978187375622d7472616e73616374696f6e206d65746164617461")]
        , expectedScripts = []
        }
    ]

-- | A transaction with a non-canonical witness script and non-canonical metadata, in one era
-- and one form of auxiliary data.
data HandBuiltTransaction = HandBuiltTransaction
    { description :: String
    , eraName :: Text
    , cbor :: ByteString
    , witnessScript :: ByteString
    , auxiliaryData :: ByteString
    }

handBuiltTransactions :: [HandBuiltTransaction]
handBuiltTransactions = mconcat
    [ [ handBuilt "shelley" plainMap transaction shelleyBody nonCanonicalMultiSig ]
    , [ handBuilt inEra auxData transaction transactionBody nonCanonicalNativeScript
      | inEra <- ["allegra", "mary"]
      , auxData <- [plainMap, shelleyMa]
      ]
    , [ handBuilt inEra auxData validTransaction transactionBody nonCanonicalNativeScript
      | inEra <- ["alonzo", "babbage", "conway"]
      , auxData <- [plainMap, shelleyMa, alonzo]
      ]
    , [ handBuilt "dijkstra" auxData transaction transactionBody nonCanonicalNativeScript
      | auxData <- [plainMap, shelleyMa, alonzo]
      ]
    ]
  where
    plainMap = ("plain-map", unsafeDecodeBase16 metadataMap)
    shelleyMa = ("Shelley-MA array", shelleyMaAuxData)
    alonzo = ("tag 259", alonzoAuxData)
    handBuilt inEra (form, auxData) layout body script = HandBuiltTransaction
        { description = toString (Text.toTitle inEra) <> " transaction with " <> form <> " metadata"
        , eraName = inEra
        , cbor = layout body (scriptWitnesses script) auxData
        , witnessScript = script
        , auxiliaryData = auxData
        }

-- | A transaction whose JSON contradicts its CBOR, with other metadata and another script.
withConflictingJson :: ByteString -> Json.Value
withConflictingJson bytes = Json.object
    [ "id" .= txId
    , "spends" .= ("inputs" :: Text)
    , "inputs" .= ([] :: [Json.Value])
    , "metadata" .= Json.object
        [ "hash" .= Text.replicate 64 "0"
        , "labels" .= Json.object [ "2" .= Json.object [ "json" .= ("xyz" :: Text) ] ]
        ]
    , "scripts" .= Json.object [ Key.fromText keyGuardHash .= keyGuard ]
    , "cbor" .= encodeBase16 bytes
    ]

-- | A transaction in the layout of Shelley to Mary, and of Dijkstra.
transaction :: ByteString -> ByteString -> ByteString -> ByteString
transaction body witnesses auxData =
    BS.singleton 0x83 <> body <> witnesses <> auxData

-- | A phase-2 valid transaction in the layout of Alonzo to Conway.
validTransaction :: ByteString -> ByteString -> ByteString -> ByteString
validTransaction body witnesses auxData =
    BS.singleton 0x84 <> body <> witnesses <> BS.singleton 0xf5 <> auxData

scriptWitnesses :: ByteString -> ByteString
scriptWitnesses script =
    unsafeDecodeBase16 "a10181" <> script

-- | A body that spends one input to one output, with no fee.
transactionBody :: ByteString
transactionBody =
    unsafeDecodeBase16 $ "a3" <> bodyFields

-- | The same body, with the time-to-live that Shelley requires.
shelleyBody :: ByteString
shelleyBody =
    unsafeDecodeBase16 $ "a4" <> bodyFields <> "0300"

bodyFields :: Text
bodyFields =
    "00" <> "81" <> inputCbor (Text.replicate 32 "aa") "00"
        <> "01" <> "81" <> outputCbor "1a000f4240"
        <> "02" <> "00"

-- | A phase-2 invalid Conway transaction with two outputs, two collateral inputs, a collateral
-- return and a spend redeemer, with its CBOR or without.
invalidTransactionJson :: Bool -> Json.Value
invalidTransactionJson hasCbor = Json.object $
    [ "id" .= invalidTransactionIdHex
    , "spends" .= ("collaterals" :: Text)
    , "inputs" .= [inputJson (Text.replicate 32 "aa") 0]
    , "collaterals" .= [inputJson (Text.replicate 32 "bb") 0, inputJson (Text.replicate 32 "bb") 1]
    , "outputs" .= [outputJson 1_000_000, outputJson 2_000_000]
    , "collateralReturn" .= outputJson 3_000_000
    , "redeemers" .=
        [ Json.object
            [ "validator" .= Json.object [ "purpose" .= ("spend" :: Text), "index" .= (0 :: Int) ]
            , "redeemer" .= ("01" :: Text)
            ]
        ]
    ]
    <> [ "cbor" .= encodeBase16 invalidTransactionCbor | hasCbor ]
  where
    inputJson :: Text -> Int -> Json.Value
    inputJson transactionId index = Json.object
        [ "transaction" .= Json.object [ "id" .= transactionId ]
        , "index" .= index
        ]
    outputJson :: Integer -> Json.Value
    outputJson lovelace = Json.object
        [ "address" .= ("61" <> keyHash)
        , "value" .= Json.object [ "ada" .= Json.object [ "lovelace" .= lovelace ] ]
        ]

invalidTransactionCbor :: ByteString
invalidTransactionCbor =
    unsafeDecodeBase16 $ "84" <> invalidTransactionBody <> witnesses <> "f4" <> "f6"
  where
    -- A spend redeemer 1 at index 0, in the map form.
    witnesses = "a1" <> "05" <> "a1" <> "820000" <> "82" <> "01" <> "820000"

invalidTransactionBody :: Text
invalidTransactionBody = mconcat
    [ "a5"
    , "00", "81", inputCbor (Text.replicate 32 "aa") "00"
    , "01", "82", outputCbor "1a000f4240", outputCbor "1a001e8480"
    , "02", "00"
    , "0d", "82", inputCbor (Text.replicate 32 "bb") "00", inputCbor (Text.replicate 32 "bb") "01"
    , "10", outputCbor "1a002dc6c0"
    ]

invalidTransactionIdHex :: Text
invalidTransactionIdHex =
    encodeBase16 . digest (Proxy @Blake2b_256) $ unsafeDecodeBase16 invalidTransactionBody

invalidTransactionId :: TransactionId
invalidTransactionId =
    transactionIdFromHex invalidTransactionIdHex

inputCbor :: Text -> Text -> Text
inputCbor transactionId index =
    "825820" <> transactionId <> index

-- | An output of the given coin, in CBOR, to the enterprise address of 'keyHash'.
outputCbor :: Text -> Text
outputCbor coin =
    "82581d61" <> keyHash <> coin

readTransactionJson :: FilePath -> IO Json.Value
readTransactionJson file =
    either (error . toText) identity <$> Json.eitherDecodeFileStrict file

readTransaction :: FilePath -> IO (Ledger.Tx Ledger.TopTx DijkstraEra)
readTransaction file = do
    hex <- decodeUtf8 <$> readFileBS file
    pure . Ledger.unwrapMempoolTx $
        unsafeDecodeCborAnn @DijkstraEra "Tx" decCBOR (toLazy . unsafeDecodeBase16 $ Text.strip hex)
