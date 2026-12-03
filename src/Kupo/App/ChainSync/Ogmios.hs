--  This Source Code Form is subject to the terms of the Mozilla Public
--  License, v. 2.0. If a copy of the MPL was not distributed with this
--  file, You can obtain one at http://mozilla.org/MPL/2.0/.

module Kupo.App.ChainSync.Ogmios
    ( connect
    , runChainSyncClient

      -- * Internal
    , intersectionNotFound
    ) where

import Kupo.Prelude

import Kupo.App.ChainSync
    ( TraceChainSync (..)
    )
import Kupo.App.Mailbox
    ( Mailbox
    , putHighFrequencyMessage
    , putIntermittentMessage
    )
import Kupo.Control.MonadLog
    ( MonadLog (..)
    , Tracer
    )
import Kupo.Control.MonadSTM
    ( MonadSTM (..)
    )
import Kupo.Control.MonadThrow
    ( MonadThrow (..)
    )
import Kupo.Data.Cardano
    ( Point
    , SlotNo
    , Tip
    , WithOrigin
    , getPointSlotNo
    , pointSlot
    )
import Kupo.Data.ChainSync
    ( IntersectionNotFoundException (..)
    )
import Kupo.Data.Ogmios
    ( NextBlockResponse (..)
    , PartialBlock (..)
    , decodeFindIntersectionResponse
    , decodeNextBlockResponse
    , encodeFindIntersectionRequest
    , encodeNextBlockRequest
    )

import qualified Network.WebSockets as WS
import qualified Network.WebSockets.Json as WS
import qualified Network.WebSockets.Tls as WSS

runChainSyncClient
    :: forall m.
        ( MonadIO m
        , MonadLog m
        , MonadSTM m
        , MonadThrow m
        )
    => Tracer IO TraceChainSync
    -> IORef Bool -- Whether Kupo has warned about bytes rebuilt from JSON in this run.
    -> Mailbox m (Tip, PartialBlock) (Tip, Point)
    -> m () -- An action to run before the main loop starts.
    -> [Point]
    -> WS.Connection
    -> m IntersectionNotFoundException
runChainSyncClient tr hasWarnedRef mailbox beforeMainLoop pts ws = do
    WS.sendJson ws (encodeFindIntersectionRequest pts)
    WS.receiveJson ws (decodeFindIntersectionResponse (intersectionNotFound pts)) >>= \case
        Left notFound -> do
            return notFound
        Right{} -> do
            beforeMainLoop
            replicateM_ 100 (WS.sendJson ws encodeNextBlockRequest)
            forever $ do
                WS.receiveJson ws decodeNextBlockResponse >>= \case
                    RollBackward tip point -> do
                        atomically (putIntermittentMessage mailbox (tip, point))
                    RollForward tip block -> do
                        warnOnRebuiltBytes block
                        atomically (putHighFrequencyMessage mailbox (tip, block))
                WS.sendJson ws encodeNextBlockRequest
  where
    warnOnRebuiltBytes PartialBlock{blockPoint, hasRebuiltBytes} =
        when hasRebuiltBytes $ do
            hasWarned <- atomicModifyIORef' hasWarnedRef (\warned -> (True, warned))
            unless hasWarned $ do
                logWith tr ChainSyncRebuiltFromJson
                    { slot = getPointSlotNo blockPoint
                    , rebuiltHint = rebuiltFromJsonHint
                    }

rebuiltFromJsonHint :: Text
rebuiltFromJsonHint = unwords
    [ "Kupo rebuilt metadata or native scripts from Ogmios' JSON, so their bytes and hashes may differ from the chain."
    , "Start Ogmios with --include-transaction-cbor; if it already runs with it, this Kupo could not decode its transaction CBOR."
    ]

--
-- Exceptions
--

intersectionNotFound
    :: [Point]
    -> WithOrigin SlotNo
    -> IntersectionNotFoundException
intersectionNotFound (fmap pointSlot -> requestedPoints) tip =
    IntersectionNotFound { requestedPoints, tip }

-- Connection

connect
    :: ConnectionStatusToggle IO
    -> String
    -> Int
    -> (WS.Connection -> IO a)
    -> IO a
connect ConnectionStatusToggle{toggleConnected} url port action =
    WSS.runClient url port (\ws -> toggleConnected >> action ws)
