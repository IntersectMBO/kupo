-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Run @cardano-cli@ against a devnet node and decode its JSON output.
module Test.Kupo.Devnet.CardanoCli
    ( -- * Node
      Node (..)
      -- * Queries
    , Tip (..)
    , queryTip
    , ProtocolParameters (..)
    , ProtocolVersion (..)
    , queryProtocolParameters
      -- * Commands
    , cardanoCli
    , CardanoCliException (..)
    ) where

import Prelude

import Control.Exception.Safe
    ( Exception
    , throwIO
    )
import Control.Monad
    ( unless
    )
import Data.Aeson
    ( FromJSON (..)
    , (.:)
    )
import Data.Text
    ( Text
    )
import Data.Word
    ( Word64
    )
import System.Environment
    ( getEnvironment
    )
import System.Exit
    ( ExitCode (..)
    )
import System.Process.Typed
    ( proc
    , readProcess
    , setEnv
    )
import System.Timeout
    ( timeout
    )

import qualified Data.Aeson as Json
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as T

-- | A devnet node that @cardano-cli@ connects to.
data Node = Node
    { nodeSocket :: FilePath
    , networkMagic :: Int
    } deriving (Eq, Show)

-- | The output of @query tip@.
data Tip = Tip
    { tipEra :: Text
    , tipSlot :: Word64
    , tipHash :: Text
    } deriving (Eq, Show)

instance FromJSON Tip where
    parseJSON = Json.withObject "Tip" $ \o -> Tip
        <$> o .: "era"
        <*> o .: "slot"
        <*> o .: "hash"

-- | Ask the node for its tip.
queryTip
    :: Node
    -- ^ The node to query.
    -> IO Tip
queryTip node = queryJson node ["query", "tip"]

-- | The parts of @query protocol-parameters@ that the tests use.
data ProtocolParameters = ProtocolParameters
    { protocolVersion :: ProtocolVersion
    , stakeAddressDeposit :: Integer
    -- ^ The lovelace that registering a stake key locks.
    } deriving (Eq, Show)

instance FromJSON ProtocolParameters where
    parseJSON = Json.withObject "ProtocolParameters" $ \o -> ProtocolParameters
        <$> o .: "protocolVersion"
        <*> o .: "stakeAddressDeposit"

data ProtocolVersion = ProtocolVersion
    { protocolMajor :: Int
    , protocolMinor :: Int
    } deriving (Eq, Show)

instance FromJSON ProtocolVersion where
    parseJSON = Json.withObject "ProtocolVersion" $ \o -> ProtocolVersion
        <$> o .: "major"
        <*> o .: "minor"

-- | Ask the node for its current protocol parameters.
queryProtocolParameters
    :: Node
    -- ^ The node to query.
    -> IO ProtocolParameters
queryProtocolParameters node = queryJson node ["query", "protocol-parameters"]

-- | Run a Dijkstra-era query and decode its JSON output.
queryJson
    :: FromJSON a
    => Node
    -- ^ The node to query.
    -> [String]
    -- ^ The query command and its arguments, without the era.
    -> IO a
queryJson node query =
    cardanoCliJson node $ "dijkstra" : query <> testnetMagic node <> ["--output-json"]

-- | Run @cardano-cli@ with @CARDANO_NODE_SOCKET_PATH@ set to the node socket and return its standard output.
-- A non-zero exit throws 'CardanoCliFailed', and a command that does not finish within a minute throws 'CardanoCliTimeout'.
cardanoCli
    :: Node
    -- ^ The node whose socket the command uses.
    -> [String]
    -- ^ Arguments to @cardano-cli@.
    -> IO BL.ByteString
cardanoCli Node{nodeSocket} args = do
    environment <- filter ((/= socketVariable) . fst) <$> getEnvironment
    let config = setEnv ((socketVariable, nodeSocket) : environment) $ proc "cardano-cli" args
    result <- timeout (timeoutSeconds * 1_000_000) $ readProcess config
    (exitCode, output, errors) <- maybe (throwIO $ CardanoCliTimeout args timeoutSeconds) pure result
    unless (exitCode == ExitSuccess) $
        throwIO . CardanoCliFailed args exitCode . T.decodeUtf8Lenient $ BL.toStrict errors
    pure output
  where
    socketVariable = "CARDANO_NODE_SOCKET_PATH"
    timeoutSeconds = 60

-- | Run a @cardano-cli@ command that prints JSON, and decode its output.
cardanoCliJson :: FromJSON a => Node -> [String] -> IO a
cardanoCliJson node args = do
    output <- cardanoCli node args
    either (throwIO . CardanoCliDecodeError args) pure $ Json.eitherDecode output

-- | The network option of the commands that talk to the node or build addresses.
testnetMagic :: Node -> [String]
testnetMagic Node{networkMagic} = ["--testnet-magic", show networkMagic]

data CardanoCliException
    = CardanoCliDecodeError [String] String
    -- ^ The arguments and the JSON decoding error.
    | CardanoCliTimeout [String] Int
    -- ^ The arguments of a command that did not finish in time, and the timeout in seconds.
    | CardanoCliFailed [String] ExitCode Text
    -- ^ The arguments of a command that exited with a failure, its exit code and its standard error.
    deriving (Show)

instance Exception CardanoCliException
