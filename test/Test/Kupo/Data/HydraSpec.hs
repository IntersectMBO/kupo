-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.
{-# LANGUAGE PatternSynonyms #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Test.Kupo.Data.HydraSpec
    ( spec
    ) where

import Kupo.Prelude

import Cardano.Ledger.Alonzo.TxWits
    ( Redeemers (..)
    , TxDats (..)
    )
import Cardano.Ledger.BaseTypes
    ( StrictMaybe (..)
    )
import Cardano.Ledger.Coin
    ( Coin (..)
    )
import Cardano.Ledger.Plutus.ExUnits
    ( ExUnits (..)
    )
import Cardano.Ledger.Val
    ( inject
    )
import Control.Lens
    ( (.~)
    )
import Data.Aeson
    ( (.:)
    , (.=)
    )
import Data.Aeson.Lens
    ( _Array
    , key
    )
import Kupo.Data.Cardano
    ( Address
    , BinaryData
    , OutputReference
    , fromConwayOutput
    , fromNativeScript
    , getScript
    , hashBinaryData
    , hashScript
    , mkOutputReference
    , pattern RequireAllOf
    , transactionIdFromText
    )
import Kupo.Data.Hydra
    ( decodeHydraMessage
    , decodePartialTransaction
    )
import Kupo.Data.PartialBlock
    ( PartialTransaction (..)
    )
import System.Directory
    ( listDirectory
    )
import Test.Hspec
    ( Spec
    , context
    , expectationFailure
    , it
    , parallel
    , runIO
    , shouldBe
    , shouldSatisfy
    )
import Test.Hspec.QuickCheck
    ( prop
    )
import Test.Kupo.Data.Generators
    ( genAddress
    , genBinaryData
    , genOutput
    , genOutputReference
    )
import Test.QuickCheck
    ( Property
    , conjoin
    , counterexample
    , generate
    , vectorOf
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
import qualified Cardano.Ledger.MempoolTx.Internal as Ledger
import qualified Cardano.Ledger.Plutus.Data as Plutus
import qualified Data.Aeson as Json
import qualified Data.Aeson.Types as Json
import qualified Data.Map as Map
import qualified Data.Text as T
import System.FilePath
    ( (</>)
    )

spec :: Spec
spec = parallel $ do
  context "JSON decoders" $ do
      context "decodeHydraMessage" $ do
          let dir = "./test/vectors/hydra/hydra-node/golden/ServerOutput"
          files <- runIO (listDirectory dir) <&> map (dir </>)
          prop "can decode test vectors" $ do
              withNumTests 1 $
                  conjoin $ map (prop_canDecodeFile (mapM decodeHydraMessage . getSamples)) files

      context "decodePartialTransaction" $ do
          let file = "./test/vectors/hydra/hydra-node/golden/ReasonablySized (SubmitTxRequest (Tx ConwayEra)).json"
          samples <- runIO $ maybe (error "Failed to decode JSON") getSamples <$> Json.decodeFileStrict file
          let isPhase2Valid sample = either (error . toText) identity $ do
                  hex <- Json.parseEither (Json.withObject "sample" (.: "cborHex")) sample
                  bytes <- first toString $ decodeBase16 (encodeUtf8 (hex :: Text))
                  tx <- bimap show Ledger.unwrapMempoolTx $
                      decodeCborAnn @ConwayEra "sample" decCBOR (fromStrict bytes)
                  pure $ case (tx :: Ledger.Tx Ledger.TopTx ConwayEra) ^. Ledger.isPhase2ValidTxL of
                      Ledger.Phase2Valid -> True
                      Ledger.Phase2Invalid -> False
          it "collects the reference scripts in the outputs of valid transactions, as the node-to-client path does" $ do
              let validSamples = filter isPhase2Valid samples
              validSamples `shouldSatisfy` (not . null)
              let txs = either (error . toText) identity $ traverse (Json.parseEither decodePartialTransaction) validSamples
              let referenceScripts tx = [ hashScript script | (_, output) <- outputs tx, Just script <- [getScript output] ]
              concatMap referenceScripts txs `shouldSatisfy` (not . null)
              [ scriptHash | tx <- txs, scriptHash <- referenceScripts tx, not $ Map.member scriptHash (scripts tx) ]
                  `shouldBe` []

      context "decodePartialTransaction by envelope type" $ do
          let message ty tx = Json.object $
                  [ "type" .= t | Just t <- [ty :: Maybe Text] ] <>
                  [ "cborHex" .= encodeBase16 (serializeCborLatest encCBOR (Ledger.UnsafeMkMempoolTx tx)) ]
          let prefix = "Error in $: Hydra transaction of type Tx ConwayEra: "
          let newDijkstraTransaction = do
                  [input, subInput] <- generate (vectorOf 2 genOutputReference)
                  [output, generatedSubOutput] <- generate (vectorOf 2 genOutput)
                  -- A reference script in this output would join the witness script in `scripts`.
                  let subOutput :: Ledger.TxOut DijkstraEra
                      subOutput = generatedSubOutput & Ledger.referenceScriptTxOutL .~ SNothing
                  datum <- generate genBinaryData
                  redeemer <- generate genBinaryData
                  let dijkstraData :: BinaryData -> Plutus.Data DijkstraEra
                      dijkstraData = Plutus.binaryDataToData . (coerce :: BinaryData -> Plutus.BinaryData DijkstraEra)
                  let script = fromNativeScript (RequireAllOf mempty)
                  let sub :: Ledger.Tx Ledger.SubTx DijkstraEra
                      sub = Ledger.mkBasicTx (Ledger.mkBasicTxBody
                          & Ledger.inputsTxBodyL .~ fromList [subInput]
                          & Ledger.outputsTxBodyL .~ fromList [subOutput])
                          & Ledger.witsTxL . Ledger.datsTxWitsL .~ TxDats (fromList [(hashBinaryData datum, dijkstraData datum)])
                          & Ledger.witsTxL . Ledger.scriptTxWitsL .~ fromList [(hashScript script, script)]
                          & Ledger.witsTxL . Ledger.rdmrsTxWitsL .~ Redeemers
                              (fromList [(Ledger.SpendingPurpose (Ledger.AsIx 0), (dijkstraData redeemer, ExUnits 0 0))])
                  let tx :: Ledger.Tx Ledger.TopTx DijkstraEra
                      tx = Ledger.mkBasicTx $ Ledger.mkBasicTxBody
                          & Ledger.inputsTxBodyL .~ fromList [input]
                          & Ledger.outputsTxBodyL .~ fromList [output]
                          & Ledger.subTransactionsTxBodyL .~ fromList [sub]
                  pure (tx, sub, input, output, subInput, subOutput, datum, redeemer, script)
          let newConwayTransaction validity = do
                  [input, input', collateral] <- generate (vectorOf 3 genOutputReference)
                  [address, address', collateralAddress] <- generate (vectorOf 3 genAddress)
                  datum <- generate genBinaryData
                  redeemer <- generate genBinaryData
                  let mkTxOut :: Address -> Ledger.TxOut ConwayEra
                      mkTxOut address'' = Ledger.mkBasicTxOut address'' (inject (Coin 2000000))
                  let conwayData :: BinaryData -> Plutus.Data ConwayEra
                      conwayData = Plutus.binaryDataToData . (coerce :: BinaryData -> Plutus.BinaryData ConwayEra)
                  let tx :: Ledger.Tx Ledger.TopTx ConwayEra
                      tx = Ledger.mkBasicTx (Ledger.mkBasicTxBody
                          & Ledger.inputsTxBodyL .~ fromList [input, input']
                          & Ledger.outputsTxBodyL .~ fromList [mkTxOut address, mkTxOut address']
                          & Ledger.collateralInputsTxBodyL .~ fromList [collateral]
                          & Ledger.collateralReturnTxBodyL .~ SJust (mkTxOut collateralAddress))
                          & Ledger.isPhase2ValidTxL .~ validity
                          & Ledger.witsTxL . Ledger.datsTxWitsL .~ TxDats (fromList [(hashBinaryData datum, conwayData datum)])
                          & Ledger.witsTxL . Ledger.rdmrsTxWitsL .~ Redeemers
                              (fromList [(Ledger.SpendingPurpose (Ledger.AsIx 1), (conwayData redeemer, ExUnits 0 0))])
                  pure (tx, fromList [input, input'] :: Set OutputReference, [mkTxOut address, mkTxOut address'], collateral, mkTxOut collateralAddress, datum, redeemer)
          it "decodes a Dijkstra transaction with its sub-transaction" $ do
              (tx, sub, input, output, subInput, subOutput, datum, redeemer, script) <- newDijkstraTransaction
              case Json.parseEither decodePartialTransaction (message (Just "Tx DijkstraEra") tx) of
                  Left e ->
                      expectationFailure e
                  Right partial -> do
                      id partial `shouldBe` Ledger.txIdTx tx
                      inputs partial `shouldBe` [input]
                      outputs partial `shouldBe` [(mkOutputReference (Ledger.txIdTx tx) 0, output)]
                      [ (id s, inputs s, outputs s) | s <- appliedSubTransactions partial ]
                          `shouldBe` [ (Ledger.txIdTx sub, [subInput], [(mkOutputReference (Ledger.txIdTx sub) 0, subOutput)]) ]
                      map datums (appliedSubTransactions partial)
                          `shouldBe` [ Map.fromList [(hashBinaryData datum, datum)] ]
                      map scripts (appliedSubTransactions partial)
                          `shouldBe` [ Map.fromList [(hashScript script, script)] ]
                      map spendRedeemers (appliedSubTransactions partial)
                          `shouldBe` [ Map.fromList [(0, redeemer)] ]
                      length (unappliedSubTransactions partial) `shouldBe` 0
          it "rejects a Dijkstra transaction under the Conway type, naming the type" $ do
              (tx, _, _, _, _, _, _, _, _) <- newDijkstraTransaction
              case Json.parseEither decodePartialTransaction (message (Just "Tx ConwayEra") tx) of
                  Left e ->
                      take (length prefix) e `shouldBe` prefix
                  Right _ ->
                      expectationFailure "expected a decoding failure"
          it "decodes a Conway transaction under another type, as before" $ do
              (tx, _, _, _, _, _, _) <- newConwayTransaction Ledger.Phase2Valid
              Json.parseEither decodePartialTransaction (message (Just "Tx BabbageEra") tx)
                  `shouldSatisfy` isRight
          it "decodes a Conway transaction without a type, as before" $ do
              (tx, _, _, _, _, _, _) <- newConwayTransaction Ledger.Phase2Valid
              Json.parseEither decodePartialTransaction (message Nothing tx)
                  `shouldSatisfy` isRight
          it "decodes a valid Conway transaction with collateral, datum and redeemer" $ do
              (tx, spent, txOuts, _, _, datum, redeemer) <- newConwayTransaction Ledger.Phase2Valid
              case Json.parseEither decodePartialTransaction (message (Just "Tx ConwayEra") tx) of
                  Left e ->
                      expectationFailure e
                  Right partial -> do
                      inputs partial `shouldBe` toList spent
                      outputs partial `shouldBe`
                          [ (mkOutputReference (id partial) ix, fromConwayOutput out) | (ix, out) <- zip [0 ..] txOuts ]
                      spendRedeemers partial `shouldBe` Map.fromList [(1, redeemer)]
                      datums partial `shouldBe` Map.fromList [(hashBinaryData datum, datum)]
                      length (appliedSubTransactions partial) `shouldBe` 0
                      length (unappliedSubTransactions partial) `shouldBe` 0
          it "spends only the collateral of an invalid Conway transaction, as the node path does" $ do
              (tx, _, txOuts, collateral, collateralOut, datum, _) <- newConwayTransaction Ledger.Phase2Invalid
              case Json.parseEither decodePartialTransaction (message (Just "Tx ConwayEra") tx) of
                  Left e ->
                      expectationFailure e
                  Right partial -> do
                      inputs partial `shouldBe` [collateral]
                      outputs partial `shouldBe`
                          [ (mkOutputReference (id partial) (fromIntegral (length txOuts)), fromConwayOutput collateralOut) ]
                      -- The redeemer points at input 1, but only the collateral input is spent.
                      spendRedeemers partial `shouldBe` Map.empty
                      datums partial `shouldBe` Map.fromList [(hashBinaryData datum, datum)]
                      length (appliedSubTransactions partial) `shouldBe` 0
                      length (unappliedSubTransactions partial) `shouldBe` 0
          it "reads the phase-2 flag from the bytes of a Conway transaction" $ do
              let input byte = "825820" <> T.replicate 32 byte <> "00"
              -- [ { inputs, outputs, fee, collateral }, {}, false, null ]
              let body = "a4" <> "0081" <> input "aa" <> "0180" <> "0200" <> "0d81" <> input "bb"
              let envelope = Json.object
                      [ "type" .= ("Tx ConwayEra" :: Text)
                      , "cborHex" .= ("84" <> body <> "a0" <> "f4" <> "f6" :: Text)
                      ]
              case Json.parseEither decodePartialTransaction envelope of
                  Left e ->
                      expectationFailure e
                  Right partial ->
                      (Just <$> inputs partial) `shouldBe`
                          [ flip mkOutputReference 0 <$> transactionIdFromText (T.replicate 32 "bb") ]
          it "decodes a Dijkstra transaction as phase-2 valid, whatever its flag" $ do
              -- The Dijkstra mempool format cannot carry `false`, so the decoder always yields a valid transaction.
              (valid, sub, input, output, _, _, _, _, _) <- newDijkstraTransaction
              let tx = valid & Ledger.isPhase2ValidTxL .~ Ledger.Phase2Invalid
              case Json.parseEither decodePartialTransaction (message (Just "Tx DijkstraEra") tx) of
                  Left e ->
                      expectationFailure e
                  Right partial -> do
                      inputs partial `shouldBe` [input]
                      outputs partial `shouldBe` [(mkOutputReference (Ledger.txIdTx tx) 0, output)]
                      (id <$> appliedSubTransactions partial) `shouldBe` [Ledger.txIdTx sub]
                      length (unappliedSubTransactions partial) `shouldBe` 0

prop_canDecodeFile
    :: (Json.Value -> Json.Parser b)
    -> FilePath
    -> Property
prop_canDecodeFile decoder vector = monadicIO $ do
    let errDecode = "Failed to decode JSON"
    value <- maybe (fail errDecode) pure =<< run (Json.decodeFileStrict vector)
    case Json.parse decoder value of
        Json.Error str -> do
            monitor $ counterexample (decodeUtf8 (Json.encode value))
            monitor $ counterexample str
            assert False
        Json.Success{} -> do
            assert True

getSamples :: Json.Value -> [Json.Value]
getSamples v =
  toList $ v ^. key "samples" . _Array
