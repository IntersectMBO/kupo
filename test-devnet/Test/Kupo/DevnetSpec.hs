-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | End-to-end tests: Kupo follows a local cardano-testnet devnet.
module Test.Kupo.DevnetSpec
    ( spec
    ) where

import Prelude

import Control.Exception.Safe
    ( onException
    )
import Control.Monad
    ( forM_
    )
import Data.IORef
    ( writeIORef
    )
import Data.List
    ( sort
    , sortOn
    )
import Data.List.NonEmpty
    ( NonEmpty
    , nonEmpty
    )
import Data.Maybe
    ( listToMaybe
    , mapMaybe
    )
import Data.Text
    ( Text
    )
import Data.Word
    ( Word64
    )
import GHC.IsList
    ( toList
    )
import Test.Hspec
    ( ActionWith
    , Spec
    , SpecWith
    , aroundAll
    , aroundWith
    , beforeAllWith
    , beforeWith
    , describe
    , it
    , shouldBe
    , shouldReturn
    )
import Test.Kupo.Devnet.CardanoCli
    ( ProtocolParameters (..)
    , ProtocolVersion (..)
    , Tip (..)
    , TxIn (..)
    , queryProtocolParameters
    , queryTip
    )
import Test.Kupo.Devnet.Cbor
    ( NativeScript (..)
    , blake2b256
    )
import Test.Kupo.Devnet.Environment
    ( Devnet (..)
    , allKupoVariants
    , keepsNonCanonicalBytes
    , kupoVariantName
    , poll
    , withDevnet
    )
import Test.Kupo.Devnet.KupoApi
    ( Checkpoint (..)
    , ConnectionStatus (..)
    , Datum (..)
    , Health (..)
    , KupoServer
    , Match (..)
    , Metadata (..)
    , Script (..)
    , Spender (..)
    , SpentAt (..)
    , getCheckpointAtSlot
    , getDatum
    , getHealth
    , getMatches
    , getMetadata
    , getScript
    , getSpentMatches
    , getSubTransactionMatches
    )
import Test.Kupo.Devnet.NonCanonical
    ( NonCanonical (..)
    , SplicedMetadata (..)
    , assetNameHex
    , splicedMetadataSchema
    , submitNonCanonical
    )
import Test.Kupo.Devnet.Scenario
    ( ExpectedMetadata (..)
    , Scenario (..)
    , expectedSpends
    , requireLoopScript
    , runScenario
    )

import qualified Data.Aeson as Json
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

-- The scenario's input is checked first, since the devnet takes minutes to start.
spec :: Spec
spec = aroundAll ((requireLoopScript >>) . withDevnet) . aroundWith recordFailure $ do
    describe "cardano-testnet" $ do
        it "runs the Dijkstra era" $ \Devnet{node} -> do
            Tip{tipEra} <- queryTip node
            tipEra `shouldBe` "Dijkstra"

        it "runs protocol version 12" $ \Devnet{node} -> do
            ProtocolParameters{protocolVersion} <- queryProtocolParameters node
            protocolMajor protocolVersion `shouldBe` 12

    forM_ allKupoVariants $ \variant ->
        describe ("Kupo through " <> kupoVariantName variant) . beforeWith (\devnet -> pure (devnet, kupos devnet variant)) $ do
            it "is connected to its chain source" $ \(_, server) -> do
                Health{connectionStatus} <- getHealth server
                connectionStatus `shouldBe` Connected

            it "has a checkpoint at the node tip" $ \(Devnet{node}, server) -> do
                Tip{tipSlot, tipHash} <- queryTip node
                checkpoint <- poll "a Kupo checkpoint at the node tip" 120 $ do
                    let notYet = Left $ "no checkpoint at slot " <> T.show tipSlot
                    maybe notYet Right <$> getCheckpointAtSlot server tipSlot
                checkpoint `shouldBe` Checkpoint{checkpointSlot = tipSlot, checkpointHash = tipHash}

    -- The scenario runs once, so that the Kupo variants index the same transactions.
    beforeAllWith (\devnet -> (devnet,) <$> runScenario devnet) $ do
        forM_ allKupoVariants $ \variant ->
            describe ("Kupo through " <> kupoVariantName variant <> ", after the scenario transactions")
                . beforeWith (\(devnet, scenario) -> pure (kupos devnet variant, scenario))
                $ scenarioSpec

        -- Transactions that Kupo rebuilds from JSON have the canonical encoding, so only the other variants keep these bytes.
        beforeAllWith setUpNonCanonical . describe "Kupo, with non-canonical encodings" $
            forM_ (filter keepsNonCanonicalBytes allKupoVariants) $ \variant ->
                describe ("through " <> kupoVariantName variant)
                    . beforeWith (\(devnet, nonCanonical) -> pure (kupos devnet variant, nonCanonical))
                    $ nonCanonicalSpec

-- | What Kupo serves after the scenario's transactions, whatever it follows the devnet through.
scenarioSpec :: SpecWith (KupoServer, Scenario)
scenarioSpec = do
    it "tags sub-transaction outputs with their sub-transaction, its index and the top-level transaction" $
        \(kupo, Scenario{topLevel, subTransaction, pairTopLevel, pairSubTransactions}) -> do
            let expectOutputs transactionId count subTransactionIndex topLevelTransactionId = do
                    outputs <- waitForOutputs kupo transactionId
                    origin <$> toList outputs
                        `shouldBe` [ (transactionId, index, subTransactionIndex, topLevelTransactionId)
                                   | index <- [0 .. count - 1]
                                   ]
            expectOutputs subTransaction 4 (Just 0) (Just topLevel)
            expectOutputs topLevel 1 Nothing Nothing
            forM_ (zip [0 ..] pairSubTransactions) $ \(position, (subId, _)) ->
                expectOutputs subId 2 (Just position) (Just pairTopLevel)
            expectOutputs pairTopLevel 1 Nothing Nothing

    it "records the transaction, the top-level transaction and the input index of each spend" $
        \(kupo, scenario@Scenario{lock, redeemerHash}) -> do
            forM_ (expectedSpends scenario) $ \(output, spender) -> do
                SpentAt{spentBy} <- waitForSpend kupo output
                (output, spentBy) `shouldBe` (output, spender)
            SpentAt{spentRedeemer} <- waitForSpend kupo $ TxIn lock 0
            redeemerHashes <- traverse blake2b256 spentRedeemer
            redeemerHashes `shouldBe` Just redeemerHash

    -- Bytes that hash to what cardano-cli computes are the bytes that cardano-cli encoded.
    it "serves inline and embedded datums, whose bytes hash to what cardano-cli computes" $
        \(kupo, Scenario{subTransaction, lock, inlineDatumHash, embeddedDatumHash, lockDatumHash}) -> do
            subOutputs <- waitForOutputs kupo subTransaction
            datumOf <$> toList subOutputs
                `shouldBe` [ (Just inlineDatumHash, Just "inline")
                           , (Just embeddedDatumHash, Just "hash")
                           , (Nothing, Nothing)
                           , (Nothing, Nothing)
                           ]
            lockOutputs <- waitForOutputs kupo lock
            datumOf (NE.head lockOutputs) `shouldBe` (Just lockDatumHash, Just "inline")
            forM_ [inlineDatumHash, embeddedDatumHash, lockDatumHash] $ \hash -> do
                datum <- getDatum kupo hash
                datumHashes <- traverse (blake2b256 . datumBytes) datum
                datumHashes `shouldBe` Just hash

    it "serves the guard native script and the Plutus V4 script with the bytes of their envelopes" $
        \(kupo, Scenario{subTransaction, lock, guardScriptHash, guardScriptCbor, loopScriptHash, loopScriptCbor, loopScriptAddress}) -> do
            subOutputs <- waitForOutputs kupo subTransaction
            matchScriptHash <$> toList subOutputs `shouldBe` [Nothing, Nothing, Just guardScriptHash, Nothing]
            lockOutputs <- waitForOutputs kupo lock
            matchScriptHash <$> toList lockOutputs `shouldBe` [Nothing, Just loopScriptHash, Nothing]
            matchAddress (NE.head lockOutputs) `shouldBe` loopScriptAddress
            getScript kupo guardScriptHash
                `shouldReturn` Just Script{scriptBytes = guardScriptCbor, scriptLanguage = "native"}
            getScript kupo loopScriptHash
                `shouldReturn` Just Script{scriptBytes = loopScriptCbor, scriptLanguage = "plutus:v4"}

    it "serves the metadata of both transaction levels, with the auxiliary data hash of the transaction body" $
        \(kupo, Scenario{topLevel, subTransaction, topLevelMetadata, subTransactionMetadata}) -> do
            let expectations =
                    [ (topLevel, Nothing, topLevelMetadata)
                    , (subTransaction, Just topLevel, subTransactionMetadata)
                    ]
            forM_ expectations $ \(transactionId, parent, ExpectedMetadata{expectedAuxiliaryDataHash, expectedSchema}) -> do
                slot <- matchCreatedAt . NE.head <$> waitForOutputs kupo transactionId
                metadata <- waitForMetadata kupo slot transactionId
                metadataSummary <$> metadata
                    `shouldBe` [(transactionId, parent, expectedAuxiliaryDataHash, expectedSchema)]
                rawHashes <- traverse (blake2b256 . metadataRaw) metadata
                rawHashes `shouldBe` [expectedAuxiliaryDataHash]

    it "indexes the transactions with a direct deposit and an account balance interval, and Kupo stays connected" $
        \(kupo, Scenario{directDeposit, balanceInterval}) -> do
            forM_ [directDeposit, balanceInterval] $ \transactionId -> do
                outputs <- waitForOutputs kupo transactionId
                origin <$> toList outputs `shouldBe` [(transactionId, 0, Nothing, Nothing)]
            Health{connectionStatus} <- getHealth kupo
            connectionStatus `shouldBe` Connected

    it "selects the outputs of the sub-transactions of a top-level transaction, and no other output" $
        \(kupo, Scenario{topLevel, subTransaction, pairTopLevel, pairSubTransactions}) -> do
            let expectSubTransactionOutputs topLevelId expected = do
                    forM_ (fst <$> expected) $ waitForOutputs kupo
                    matches <- getSubTransactionMatches kupo topLevelId
                    sort (origin <$> matches) `shouldBe` sort
                        [ (subId, index, Just position, Just topLevelId)
                        | (position, (subId, count)) <- zip [0 ..] expected
                        , index <- [0 .. count - 1]
                        ]
            expectSubTransactionOutputs pairTopLevel [(subId, 2) | (subId, _) <- pairSubTransactions]
            expectSubTransactionOutputs topLevel [(subTransaction, 4)]

-- | What Kupo serves after the transactions with non-canonical encodings, whatever it follows the devnet through.
nonCanonicalSpec :: SpecWith (KupoServer, NonCanonical)
nonCanonicalSpec = do
    -- The ledger checks witness scripts against their policy id or address, so these hashes are the ones on chain.
    it "serves witness native scripts with their non-canonical bytes, under the hashes of those bytes" $
        \(kupo, NonCanonical{witnessScriptMintId, mintingScripts, lockingScript, lockingScriptAddress, witnessScriptSpendId}) -> do
            outputs <- waitForOutputs kupo witnessScriptMintId
            matchAddress (NE.head outputs) `shouldBe` lockingScriptAddress
            matchAssets <$> toList outputs
                `shouldBe` [mempty, Map.fromList [(assetOf policy, quantity) | (policy, quantity) <- mintingScripts]]
            SpentAt{spentBy} <- waitForSpend kupo $ TxIn witnessScriptMintId 0
            spentBy `shouldBe` Spender witnessScriptSpendId Nothing 0
            forM_ (lockingScript : fmap fst mintingScripts) $ \script ->
                getScript kupo (nativeScriptHash script) `shouldReturn` Just (servedNativeScript script)

    it "serves non-canonical metadata with its bytes on chain, and the auxiliary data hash of the transaction body" $
        \(kupo, NonCanonical{splicedMetadata}) ->
            forM_ splicedMetadata $ expectSplicedMetadata kupo

    it "serves non-canonical reference native scripts with their bytes on chain, under the hashes of those bytes" $
        \(kupo, NonCanonical{referenceScriptTransactionId, splicedReferenceScripts}) -> do
            outputs <- waitForOutputs kupo referenceScriptTransactionId
            matchScriptHash <$> toList outputs
                `shouldBe` (Just . nativeScriptHash <$> splicedReferenceScripts) <> [Nothing]
            forM_ splicedReferenceScripts $ \script ->
                getScript kupo (nativeScriptHash script) `shouldReturn` Just (servedNativeScript script)

    it "keeps the non-canonical bytes of the metadata and native scripts of a sub-transaction" $
        \( kupo
          , NonCanonical
                { splicedTopLevelId
                , splicedSubTransactionId
                , subTransactionReferenceScript
                , subTransactionMintingScript
                , subTransactionSplicedMetadata
                }
          ) -> do
            outputs <- waitForOutputs kupo splicedSubTransactionId
            origin <$> toList outputs
                `shouldBe` [(splicedSubTransactionId, index, Just 0, Just splicedTopLevelId) | index <- [0 .. 2]]
            matchScriptHash <$> toList outputs
                `shouldBe` [Just $ nativeScriptHash subTransactionReferenceScript, Nothing, Nothing]
            matchAssets <$> toList outputs
                `shouldBe` [mempty, Map.singleton (assetOf subTransactionMintingScript) 3, mempty]
            forM_ [subTransactionReferenceScript, subTransactionMintingScript] $ \script ->
                getScript kupo (nativeScriptHash script) `shouldReturn` Just (servedNativeScript script)
            forM_ subTransactionSplicedMetadata $ expectSplicedMetadata kupo

-- | Submit the transactions with non-canonical encodings, once the scenario has run.
setUpNonCanonical :: (Devnet, Scenario) -> IO (Devnet, NonCanonical)
setUpNonCanonical (devnet, Scenario{scenarioContext, scenarioKeyHash, scenarioFunds}) =
    (devnet,) <$> submitNonCanonical scenarioContext scenarioKeyHash scenarioFunds

-- | Record a failed test, so that the devnet prints its logs once, when it stops.
recordFailure :: ActionWith Devnet -> ActionWith Devnet
recordFailure test devnet =
    test devnet `onException` writeIORef (hasFailedTest devnet) True

-- | Check that Kupo serves the metadata of a transaction with the bytes that the test spliced into it, and their hash.
expectSplicedMetadata :: KupoServer -> SplicedMetadata -> IO ()
expectSplicedMetadata server expected = do
    let SplicedMetadata
            { splicedTransactionId
            , splicedTopLevelTransactionId
            , splicedAuxiliaryData
            , splicedAuxiliaryDataHash
            } = expected
    slot <- matchCreatedAt . NE.head <$> waitForOutputs server splicedTransactionId
    metadata <- waitForMetadata server slot splicedTransactionId
    metadataSummary <$> metadata
        `shouldBe` [(splicedTransactionId, splicedTopLevelTransactionId, splicedAuxiliaryDataHash, splicedMetadataSchema)]
    metadataRaw <$> metadata `shouldBe` [splicedAuxiliaryData]
    blake2b256 splicedAuxiliaryData `shouldReturn` splicedAuxiliaryDataHash

-- | The outputs of a transaction by output index, once Kupo has indexed them.
waitForOutputs :: KupoServer -> Text -> IO (NonEmpty Match)
waitForOutputs server transactionId =
    poll ("Kupo to index the outputs of " <> transactionId) 60 $
        maybe (Left "no output yet") Right . nonEmpty . sortOn matchOutputIndex
            <$> getMatches server ("*@" <> transactionId)

-- | The metadata of a transaction, once Kupo has indexed it.
waitForMetadata :: KupoServer -> Word64 -> Text -> IO [Metadata]
waitForMetadata server slot transactionId =
    poll ("Kupo to index the metadata of " <> transactionId) 60 $ do
        metadata <- getMetadata server slot transactionId
        pure $ if null metadata then Left "no metadata yet" else Right metadata

-- | Where Kupo saw an output spent, once it has indexed the spend.
waitForSpend :: KupoServer -> TxIn -> IO SpentAt
waitForSpend server TxIn{txInId, txInIndex} =
    poll ("Kupo to index the spend of " <> outputReference) 60 $
        maybe (Left "the output is not spent yet") Right . listToMaybe . mapMaybe matchSpentAt
            <$> getSpentMatches server outputReference
  where
    outputReference = T.show txInIndex <> "@" <> txInId

-- | Where an output comes from: its transaction and output index, and its sub-transaction index and top-level transaction.
origin :: Match -> (Text, Word, Maybe Word, Maybe Text)
origin Match{matchTransactionId, matchOutputIndex, matchSubTransactionIndex, matchTopLevelTransactionId} =
    (matchTransactionId, matchOutputIndex, matchSubTransactionIndex, matchTopLevelTransactionId)

-- | The hash and type of the datum of an output.
datumOf :: Match -> (Maybe Text, Maybe Text)
datumOf Match{matchDatumHash, matchDatumType} = (matchDatumHash, matchDatumType)

-- | The id, top-level transaction, auxiliary data hash and JSON schema of the metadata.
metadataSummary :: Metadata -> (Text, Maybe Text, Text, Json.Value)
metadataSummary Metadata{metadataTransactionId, metadataTopLevelTransactionId, metadataHash, metadataSchema} =
    (metadataTransactionId, metadataTopLevelTransactionId, metadataHash, metadataSchema)

-- | What Kupo serves for a native script.
servedNativeScript :: NativeScript -> Script
servedNativeScript NativeScript{nativeScriptCbor} = Script{scriptBytes = nativeScriptCbor, scriptLanguage = "native"}

-- | The asset @6b@ under a native policy, as Kupo names it.
assetOf :: NativeScript -> Text
assetOf NativeScript{nativeScriptHash} = nativeScriptHash <> "." <> assetNameHex
