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
import Data.IORef
    ( writeIORef
    )
import Test.Hspec
    ( ActionWith
    , Spec
    , aroundAll
    , aroundWith
    , describe
    , it
    , shouldBe
    )
import Test.Kupo.Devnet.CardanoCli
    ( ProtocolParameters (..)
    , ProtocolVersion (..)
    , Tip (..)
    , queryProtocolParameters
    , queryTip
    )
import Test.Kupo.Devnet.Environment
    ( Devnet (..)
    , poll
    , withDevnet
    )
import Test.Kupo.Devnet.KupoApi
    ( Checkpoint (..)
    , ConnectionStatus (..)
    , Health (..)
    , getCheckpointAtSlot
    , getHealth
    )

import qualified Data.Text as T

spec :: Spec
spec = aroundAll withDevnet . aroundWith recordFailure $ do
    describe "cardano-testnet" $ do
        it "runs the Dijkstra era" $ \Devnet{node} -> do
            Tip{tipEra} <- queryTip node
            tipEra `shouldBe` "Dijkstra"

        it "runs protocol version 12" $ \Devnet{node} -> do
            ProtocolParameters{protocolVersion} <- queryProtocolParameters node
            protocolMajor protocolVersion `shouldBe` 12

    describe "Kupo" $ do
        it "is connected to the block producer" $ \Devnet{kupo} -> do
            Health{connectionStatus} <- getHealth kupo
            connectionStatus `shouldBe` Connected

        it "has a checkpoint at the node tip" $ \Devnet{node, kupo} -> do
            Tip{tipSlot, tipHash} <- queryTip node
            checkpoint <- poll "a Kupo checkpoint at the node tip" 120 $ do
                let notYet = Left $ "no checkpoint at slot " <> T.show tipSlot
                maybe notYet Right <$> getCheckpointAtSlot kupo tipSlot
            checkpoint `shouldBe` Checkpoint{checkpointSlot = tipSlot, checkpointHash = tipHash}

-- | Record a failed test, so that the devnet prints its logs once, when it stops.
recordFailure :: ActionWith Devnet -> ActionWith Devnet
recordFailure test devnet =
    test devnet `onException` writeIORef (hasFailedTest devnet) True
