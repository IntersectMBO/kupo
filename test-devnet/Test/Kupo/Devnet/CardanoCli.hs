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
    , queryUtxo
      -- * Transactions
    , TxIn (..)
    , txInArgs
    , renderTxIn
    , transactionId
    , subTransactionId
    , minimumFee
    , readCborHex
    , editCborHex
    , writeTextEnvelope
      -- * Commands
    , cardanoCli
    , runCardanoCli
    , cardanoCliText
    , testnetMagic
    , CardanoCliException (..)
    ) where

import Prelude

import Control.Exception.Safe
    ( Exception
    , throwIO
    )
import Control.Monad
    ( unless
    , void
    )
import Data.Aeson
    ( FromJSON (..)
    , (.:)
    , (.=)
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
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.Aeson.Types as Json
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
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

-- | Ask the node for the unspent outputs that match the filters, with their lovelace.
-- The keys are output references, as 'renderTxIn' writes them.
queryUtxo
    :: Node
    -- ^ The node to query.
    -> [String]
    -- ^ Filters such as @--address@ or @--tx-in@.
    -> IO (Map Text Integer)
queryUtxo node filters =
    fmap utxoLovelace <$> queryJson node ("query" : "utxo" : filters)

newtype UtxoOutput = UtxoOutput
    { utxoLovelace :: Integer
    }

instance FromJSON UtxoOutput where
    parseJSON = Json.withObject "UtxoOutput" $ \o -> UtxoOutput
        <$> (o .: "value" >>= (.: "lovelace"))

-- | A reference to a transaction output.
data TxIn = TxIn
    { txInId :: Text
    , txInIndex :: Word
    } deriving (Eq, Ord, Show)

-- | The @--tx-in@ options that name the given outputs.
txInArgs
    :: [TxIn]
    -- ^ The outputs to name.
    -> [String]
txInArgs outputs = concat [["--tx-in", renderTxIn output] | output <- outputs]

-- | The output reference as @cardano-cli@ takes it: @<transaction id>#<output index>@.
renderTxIn :: TxIn -> String
renderTxIn TxIn{txInId, txInIndex} = T.unpack txInId <> "#" <> show txInIndex

-- | The id of a transaction.
transactionId
    :: Node
    -- ^ The node of the network.
    -> FilePath
    -- ^ The transaction body or the signed transaction.
    -> IO Text
transactionId node file =
    txHash <$> cardanoCliJson node ["dijkstra", "transaction", "txid", "--tx-file", file]

-- | The id of a sub-transaction.
subTransactionId
    :: Node
    -- ^ The node of the network.
    -> FilePath
    -- ^ The unsigned sub-transaction: the command rejects a signed one.
    -> IO Text
subTransactionId node file =
    txHash <$> cardanoCliJson node ["dijkstra", "sub-transaction", "txid", "--sub-tx-file", file]

newtype TxHash = TxHash
    { txHash :: Text
    }

instance FromJSON TxHash where
    parseJSON = Json.withObject "TxHash" $ \o -> TxHash
        <$> o .: "txhash"

-- | The minimum fee of a transaction that one key signs.
minimumFee
    :: Node
    -- ^ The node of the network.
    -> FilePath
    -- ^ The transaction body.
    -> FilePath
    -- ^ The protocol parameters, as @query protocol-parameters@ writes them.
    -> IO Integer
minimumFee node file protocolParameters = do
    let args =
            [ "dijkstra", "transaction", "calculate-min-fee"
            , "--tx-body-file", file
            , "--protocol-params-file", protocolParameters
            , "--witness-count", "1"
            , "--output-json"
            ]
    estimatedFee <$> cardanoCliJson node (args <> testnetMagic node)

newtype FeeEstimate = FeeEstimate
    { estimatedFee :: Integer
    }

instance FromJSON FeeEstimate where
    parseJSON = Json.withObject "FeeEstimate" $ \o -> FeeEstimate
        <$> o .: "fee"

-- | The CBOR, in hex, of a text envelope such as a transaction or a script file.
readCborHex
    :: FilePath
    -- ^ The text envelope.
    -> IO Text
readCborHex file =
    Json.eitherDecodeFileStrict file >>= either (throwIO . EnvelopeDecodeError file) (pure . cborHex)

-- | Copy a text envelope with its CBOR changed, keeping its type and description.
editCborHex
    :: (Text -> IO Text)
    -- ^ The change, on the CBOR in hex.
    -> FilePath
    -- ^ The text envelope to copy.
    -> FilePath
    -- ^ The copy.
    -> IO ()
editCborHex edit source target = do
    envelope <- Json.eitherDecodeFileStrict source >>= either (throwIO . EnvelopeDecodeError source) pure
    TextEnvelope{cborHex} <- either (throwIO . EnvelopeDecodeError source) pure $
        Json.parseEither parseJSON (Json.Object envelope)
    edited <- edit cborHex
    Json.encodeFile target $ KeyMap.insert "cborHex" (Json.String edited) envelope

newtype TextEnvelope = TextEnvelope
    { cborHex :: Text
    }

instance FromJSON TextEnvelope where
    parseJSON = Json.withObject "TextEnvelope" $ \o -> TextEnvelope
        <$> o .: "cborHex"

-- | Write a text envelope that @cardano-cli@ reads, such as a script file.
writeTextEnvelope
    :: FilePath
    -- ^ The file to write.
    -> Text
    -- ^ The type of the envelope, such as @SimpleScript@.
    -> Text
    -- ^ The CBOR of the content, in hex.
    -> IO ()
writeTextEnvelope file envelopeType cbor =
    Json.encodeFile file $ Json.object
        [ "type" .= envelopeType
        , "description" .= ("" :: Text)
        , "cborHex" .= cbor
        ]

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

-- | Run @cardano-cli@ for its effect only.
runCardanoCli
    :: Node
    -- ^ The node whose socket the command uses.
    -> [String]
    -- ^ Arguments to @cardano-cli@.
    -> IO ()
runCardanoCli node = void . cardanoCli node

-- | Run a @cardano-cli@ command that prints one value, such as a hash or an address.
cardanoCliText
    :: Node
    -- ^ The node whose socket the command uses.
    -> [String]
    -- ^ Arguments to @cardano-cli@.
    -> IO Text
cardanoCliText node args =
    T.strip . T.decodeUtf8Lenient . BL.toStrict <$> cardanoCli node args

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
    | EnvelopeDecodeError FilePath String
    -- ^ A text envelope that does not decode, and the JSON decoding error.
    deriving (Show)

instance Exception CardanoCliException
