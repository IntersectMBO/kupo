-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.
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
    ( (.=)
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
    , getScript
    , hashBinaryData
    , hashScript
    , mkOutputReference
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
import qualified Cardano.Ledger.Plutus.Data as Plutus
import qualified Data.Aeson as Json
import qualified Data.Aeson.Types as Json
import qualified Data.Map as Map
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
          it "collects the reference scripts in the outputs, as the node-to-client path does" $ do
              let txs = either (error . toText) identity $ traverse (Json.parseEither decodePartialTransaction) samples
              let referenceScripts tx = [ hashScript script | (_, output) <- outputs tx, Just script <- [getScript output] ]
              concatMap referenceScripts txs `shouldSatisfy` (not . null)
              [ scriptHash | tx <- txs, scriptHash <- referenceScripts tx, not $ Map.member scriptHash (scripts tx) ]
                  `shouldBe` []

      context "decodePartialTransaction by envelope type" $ do
          let message ty tx = Json.object $
                  [ "type" .= t | Just t <- [ty :: Maybe Text] ] <>
                  [ "cborHex" .= encodeBase16 (serializeCborLatest encCBOR tx) ]
          let prefix = "Error in $: Hydra transaction of type Tx ConwayEra: "
          let newDijkstraTransaction = do
                  [input, subInput] <- generate (vectorOf 2 genOutputReference)
                  [output, subOutput] <- generate (vectorOf 2 genOutput)
                  let sub :: Ledger.Tx Ledger.SubTx DijkstraEra
                      sub = Ledger.mkBasicTx $ Ledger.mkBasicTxBody
                          & Ledger.inputsTxBodyL .~ fromList [subInput]
                          & Ledger.outputsTxBodyL .~ fromList [subOutput]
                  let tx :: Ledger.Tx Ledger.TopTx DijkstraEra
                      tx = Ledger.mkBasicTx $ Ledger.mkBasicTxBody
                          & Ledger.inputsTxBodyL .~ fromList [input]
                          & Ledger.outputsTxBodyL .~ fromList [output]
                          & Ledger.subTransactionsTxBodyL .~ fromList [sub]
                  pure (tx, sub, input, output, subInput, subOutput)
          let newConwayTransaction = do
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
                          & Ledger.isPhase2ValidTxL .~ Ledger.Phase2Invalid
                          & Ledger.witsTxL . Ledger.datsTxWitsL .~ TxDats (fromList [(hashBinaryData datum, conwayData datum)])
                          & Ledger.witsTxL . Ledger.rdmrsTxWitsL .~ Redeemers
                              (fromList [(Ledger.SpendingPurpose (Ledger.AsIx 1), (conwayData redeemer, ExUnits 0 0))])
                  pure (tx, fromList [input, input'], [mkTxOut address, mkTxOut address'], datum, redeemer)
          it "decodes a Dijkstra transaction with its sub-transaction" $ do
              (tx, sub, input, output, subInput, subOutput) <- newDijkstraTransaction
              case Json.parseEither decodePartialTransaction (message (Just "Tx DijkstraEra") tx) of
                  Left e ->
                      expectationFailure e
                  Right partial -> do
                      id partial `shouldBe` Ledger.txIdTx tx
                      inputs partial `shouldBe` [input]
                      outputs partial `shouldBe` [(mkOutputReference (Ledger.txIdTx tx) 0, output)]
                      [ (id s, inputs s, outputs s) | s <- appliedSubTransactions partial ]
                          `shouldBe` [ (Ledger.txIdTx sub, [subInput], [(mkOutputReference (Ledger.txIdTx sub) 0, subOutput)]) ]
                      length (unappliedSubTransactions partial) `shouldBe` 0
          it "rejects a Dijkstra transaction under the Conway type, naming the type" $ do
              (tx, _, _, _, _, _) <- newDijkstraTransaction
              case Json.parseEither decodePartialTransaction (message (Just "Tx ConwayEra") tx) of
                  Left e ->
                      take (length prefix) e `shouldBe` prefix
                  Right _ ->
                      expectationFailure "expected a decoding failure"
          it "decodes a Conway transaction under another type, as before" $ do
              (tx, _, _, _, _) <- newConwayTransaction
              Json.parseEither decodePartialTransaction (message (Just "Tx BabbageEra") tx)
                  `shouldSatisfy` isRight
          it "decodes a Conway transaction without a type, as before" $ do
              (tx, _, _, _, _) <- newConwayTransaction
              Json.parseEither decodePartialTransaction (message Nothing tx)
                  `shouldSatisfy` isRight
          it "keeps the Conway behaviour for an invalid transaction with collateral, datum and redeemer" $ do
              (tx, spent, txOuts, datum, redeemer) <- newConwayTransaction
              case Json.parseEither decodePartialTransaction (message (Just "Tx ConwayEra") tx) of
                  Left e ->
                      expectationFailure e
                  Right partial -> do
                      inputs partial `shouldBe` toList (spent :: Set OutputReference)
                      outputs partial `shouldBe`
                          [ (mkOutputReference (id partial) ix, fromConwayOutput out) | (ix, out) <- zip [0 ..] txOuts ]
                      spendRedeemers partial `shouldBe` Map.fromList [(1, redeemer)]
                      datums partial `shouldBe` Map.fromList [(hashBinaryData datum, datum)]
                      length (appliedSubTransactions partial) `shouldBe` 0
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
