-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | A client for the parts of Kupo's HTTP API that the devnet tests use.
-- It talks to the executable only, without Kupo's own types.
module Test.Kupo.Devnet.KupoApi
    ( -- * Server
      KupoServer (..)
      -- * Health
    , Health (..)
    , ConnectionStatus (..)
    , getHealth
      -- * Checkpoints
    , Checkpoint (..)
    , getCheckpointAtSlot
      -- * Errors
    , KupoApiException (..)
    ) where

import Prelude

import Control.Exception.Safe
    ( Exception
    , throwIO
    )
import Data.Aeson
    ( FromJSON (..)
    , (.:)
    , (.:?)
    )
import Data.Text
    ( Text
    )
import Data.Word
    ( Word64
    )
import Network.HTTP.Client
    ( Manager
    , Request (..)
    , httpLbs
    , parseRequest
    , responseBody
    )
import Network.HTTP.Types.Header
    ( hAccept
    )

import qualified Data.Aeson as Json
import qualified Data.ByteString.Lazy as BL

-- | A running Kupo, listening on the loopback interface.
data KupoServer = KupoServer
    { kupoManager :: Manager
    , kupoPort :: Int
    }

-- | The output of @GET /health@.
data Health = Health
    { connectionStatus :: ConnectionStatus
    , mostRecentCheckpoint :: Maybe Word64
    , mostRecentNodeTip :: Maybe Word64
    } deriving (Eq, Show)

instance FromJSON Health where
    parseJSON = Json.withObject "Health" $ \o -> Health
        <$> o .: "connection_status"
        <*> o .:? "most_recent_checkpoint"
        <*> o .:? "most_recent_node_tip"

data ConnectionStatus
    = Connected
    | Disconnected
    deriving (Eq, Show)

instance FromJSON ConnectionStatus where
    parseJSON = Json.withText "ConnectionStatus" $ \case
        "connected" -> pure Connected
        "disconnected" -> pure Disconnected
        status -> fail $ "unknown connection status: " <> show status

-- | Ask Kupo for its health; Kupo answers with a 503 status while it is disconnected.
getHealth
    :: KupoServer
    -- ^ The Kupo to ask.
    -> IO Health
getHealth server = getJson server "/health"

-- | A point that Kupo has indexed.
data Checkpoint = Checkpoint
    { checkpointSlot :: Word64
    , checkpointHash :: Text
    } deriving (Eq, Show)

instance FromJSON Checkpoint where
    parseJSON = Json.withObject "Checkpoint" $ \o -> Checkpoint
        <$> o .: "slot_no"
        <*> o .: "header_hash"

-- | Ask Kupo for its checkpoint at exactly this slot, if it has one.
getCheckpointAtSlot
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Word64
    -- ^ The slot of the checkpoint.
    -> IO (Maybe Checkpoint)
getCheckpointAtSlot server slot =
    getJson server $ "/checkpoints/" <> show slot <> "?strict"

-- | Send a GET request and decode the JSON response body, whatever its status.
getJson
    :: FromJSON a
    => KupoServer
    -- ^ The Kupo to ask.
    -> String
    -- ^ The path and query string of the request.
    -> IO a
getJson KupoServer{kupoManager, kupoPort} path = do
    request <- parseRequest $ "http://127.0.0.1:" <> show kupoPort <> path
    response <- httpLbs request{requestHeaders = [(hAccept, "application/json")]} kupoManager
    let body = responseBody response
    either (throwIO . KupoApiDecodeError path body) pure $ Json.eitherDecode body

data KupoApiException
    = KupoApiDecodeError String BL.ByteString String
    -- ^ The request path, the response body and the JSON decoding error.
    deriving (Show)

instance Exception KupoApiException
