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
      -- * Matches
    , Match (..)
    , SpentAt (..)
    , Spender (..)
    , getMatches
    , getSpentMatches
    , getSubTransactionMatches
      -- * Datums, scripts and metadata
    , Datum (..)
    , getDatum
    , Script (..)
    , getScript
    , Metadata (..)
    , getMetadata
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
import Data.Map.Strict
    ( Map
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
import qualified Data.Text as T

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

-- | An output that Kupo has indexed.
data Match = Match
    { matchTransactionId :: Text
    , matchOutputIndex :: Word
    , matchSubTransactionIndex :: Maybe Word
    -- ^ The position of the sub-transaction in its top-level transaction, for a sub-transaction output.
    , matchTopLevelTransactionId :: Maybe Text
    -- ^ The top-level transaction that embeds the sub-transaction, for a sub-transaction output.
    , matchAddress :: Text
    , matchDatumHash :: Maybe Text
    , matchDatumType :: Maybe Text
    , matchScriptHash :: Maybe Text
    , matchCreatedAt :: Word64
    -- ^ The slot of the block that holds the output.
    , matchSpentAt :: Maybe SpentAt
    , matchAssets :: Map Text Integer
    -- ^ The quantity of each asset in the output, by @<policy id>.<asset name>@.
    } deriving (Eq, Show)

instance FromJSON Match where
    parseJSON = Json.withObject "Match" $ \o -> Match
        <$> o .: "transaction_id"
        <*> o .: "output_index"
        <*> o .:? "sub_transaction_index"
        <*> o .:? "top_level_transaction_id"
        <*> o .: "address"
        <*> o .:? "datum_hash"
        <*> o .:? "datum_type"
        <*> o .:? "script_hash"
        <*> (o .: "created_at" >>= (.: "slot_no"))
        <*> o .:? "spent_at"
        <*> (o .: "value" >>= (.: "assets"))

-- | Where Kupo saw an output spent.
data SpentAt = SpentAt
    { spentBy :: Spender
    , spentRedeemer :: Maybe Text
    -- ^ The redeemer in CBOR, in hex, for an output that a script locks.
    } deriving (Eq, Show)

instance FromJSON SpentAt where
    parseJSON = Json.withObject "SpentAt" $ \o -> SpentAt
        <$> parseJSON (Json.Object o)
        <*> o .:? "redeemer"

-- | The transaction that spends an output, and the position of the output among its inputs.
data Spender = Spender
    { spenderTransactionId :: Text
    , spenderTopLevelTransactionId :: Maybe Text
    -- ^ The top-level transaction that embeds the spender, when the spender is a sub-transaction.
    , spenderInputIndex :: Word
    } deriving (Eq, Show)

instance FromJSON Spender where
    parseJSON = Json.withObject "Spender" $ \o -> Spender
        <$> o .: "transaction_id"
        <*> o .:? "top_level_transaction_id"
        <*> o .: "input_index"

-- | Ask Kupo for the outputs that match a pattern, spent or not.
getMatches
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Text
    -- ^ A pattern such as @*\@<transaction id>@ or @<output index>\@<transaction id>@.
    -> IO [Match]
getMatches server matchPattern =
    getJson server $ "/matches/" <> T.unpack matchPattern

-- | Ask Kupo for the spent outputs that match a pattern.
getSpentMatches
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Text
    -- ^ A pattern such as @*\@<transaction id>@ or @<output index>\@<transaction id>@.
    -> IO [Match]
getSpentMatches server matchPattern =
    getJson server $ "/matches/" <> T.unpack matchPattern <> "?spent"

-- | Ask Kupo for the outputs of the sub-transactions that a top-level transaction embeds.
getSubTransactionMatches
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Text
    -- ^ The id of the top-level transaction.
    -> IO [Match]
getSubTransactionMatches server topLevelTransactionId =
    getJson server $ "/matches/*?top_level_transaction_id=" <> T.unpack topLevelTransactionId

-- | A datum that Kupo serves.
newtype Datum = Datum
    { datumBytes :: Text
    -- ^ The datum in CBOR, in hex.
    } deriving (Eq, Show)

instance FromJSON Datum where
    parseJSON = Json.withObject "Datum" $ \o -> Datum
        <$> o .: "datum"

-- | Ask Kupo for a datum by its hash.
getDatum
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Text
    -- ^ The datum hash.
    -> IO (Maybe Datum)
getDatum server hash =
    getJson server $ "/datums/" <> T.unpack hash

-- | A script that Kupo serves.
data Script = Script
    { scriptBytes :: Text
    -- ^ The script in hex, as in the @cborHex@ of its text envelope.
    , scriptLanguage :: Text
    } deriving (Eq, Show)

instance FromJSON Script where
    parseJSON = Json.withObject "Script" $ \o -> Script
        <$> o .: "script"
        <*> o .: "language"

-- | Ask Kupo for a script by its hash.
getScript
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Text
    -- ^ The script hash.
    -> IO (Maybe Script)
getScript server hash =
    getJson server $ "/scripts/" <> T.unpack hash

-- | The metadata of a transaction, as Kupo serves it.
data Metadata = Metadata
    { metadataTransactionId :: Text
    , metadataTopLevelTransactionId :: Maybe Text
    -- ^ The top-level transaction that embeds the transaction, when it is a sub-transaction.
    , metadataHash :: Text
    , metadataRaw :: Text
    -- ^ The auxiliary data in CBOR, in hex.
    , metadataSchema :: Json.Value
    -- ^ The metadata in the detailed JSON schema of @cardano-cli@.
    } deriving (Eq, Show)

instance FromJSON Metadata where
    parseJSON = Json.withObject "Metadata" $ \o -> Metadata
        <$> o .: "transaction_id"
        <*> o .:? "top_level_transaction_id"
        <*> o .: "hash"
        <*> o .: "raw"
        <*> o .: "schema"

-- | Ask Kupo for the metadata of one transaction in a block.
getMetadata
    :: KupoServer
    -- ^ The Kupo to ask.
    -> Word64
    -- ^ The slot of the block.
    -> Text
    -- ^ The transaction id.
    -> IO [Metadata]
getMetadata server slot transactionId =
    getJson server $ "/metadata/" <> show slot <> "?transaction_id=" <> T.unpack transactionId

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
