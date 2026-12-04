-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Build, sign and submit transactions with @cardano-cli@, funded by a wallet of the devnet.
module Test.Kupo.Devnet.Transaction
    ( Handle (..)
    , buildAndSubmit
    , build
    , buildRawWithFee
    , signSubTransaction
    , submit
    , waitForUnspent
    , pay
    , writeScriptData
    ) where

import Prelude

import Control.Exception.Safe
    ( try
    )
import Data.Bifunctor
    ( first
    )
import Data.Text
    ( Text
    )
import System.FilePath
    ( (-<.>)
    , (</>)
    )
import Test.Kupo.Devnet.CardanoCli
    ( CardanoCliException
    , Node
    , TxIn
    , cardanoCliText
    , minimumFee
    , queryUtxo
    , renderTxIn
    , runCardanoCli
    , testnetMagic
    , transactionId
    , txInArgs
    )
import Test.Kupo.Devnet.Environment
    ( Wallet (..)
    , poll
    )

import qualified Data.Aeson as Json
import qualified Data.Map.Strict as Map
import qualified Data.Text as T

-- | What building, signing and submitting transactions needs.
data Handle = Handle
    { handleNode :: Node
    -- ^ The node that the transactions go to.
    , handleDir :: FilePath
    -- ^ The directory of the transaction files.
    , handleWallet :: Wallet
    -- ^ The wallet that funds and signs every transaction, and receives every output that no script locks.
    }

-- | Build a transaction that sends the change to the wallet, sign it with the wallet key and submit it.
-- Return the transaction id.
buildAndSubmit
    :: Handle
    -- ^ The handle to build and submit with.
    -> String
    -- ^ The name of the transaction files.
    -> [String]
    -- ^ The inputs, outputs and other options of @transaction build@.
    -> IO Text
buildAndSubmit handle@Handle{handleWallet} name args = do
    body <- build handle name args
    submit handle body [walletSigningKey handleWallet]

-- | Build a transaction that sends the change to the wallet; return the file of its body.
build
    :: Handle
    -- ^ The handle to build with.
    -> String
    -- ^ The name of the transaction files.
    -> [String]
    -- ^ The inputs, outputs and other options of @transaction build@.
    -> IO FilePath
build Handle{handleNode, handleDir, handleWallet} name args = do
    let body = handleDir </> name <> ".tx"
    runCardanoCli handleNode $
        ["dijkstra", "transaction", "build"]
            <> testnetMagic handleNode
            <> args
            <> ["--change-address", T.unpack $ walletAddress handleWallet, "--out-file", body]
    pure body

-- | Build a transaction that pays its minimum fee and a margin, since @transaction build@ cannot embed sub-transactions.
-- The arguments depend on the fee, which the outputs must leave over; return the file of the body.
buildRawWithFee
    :: Handle
    -- ^ The handle to build with.
    -> FilePath
    -- ^ The protocol parameters, as @query protocol-parameters@ writes them.
    -> String
    -- ^ The name of the transaction files.
    -> (Integer -> [String])
    -- ^ The options of @transaction build-raw@ other than the fee, for a given fee.
    -> IO FilePath
buildRawWithFee Handle{handleNode, handleDir} protocolParametersFile name argsWithFee = do
    let draft = handleDir </> name <> ".draft"
        body = handleDir </> name <> ".tx"
        buildRaw fee file = runCardanoCli handleNode $
            ["dijkstra", "transaction", "build-raw"]
                <> argsWithFee fee
                <> ["--fee", show fee, "--out-file", file]
    buildRaw 0 draft
    -- The margin covers the bytes that the splice adds after the fee was computed.
    fee <- (+ 1_000) <$> minimumFee handleNode draft protocolParametersFile
    buildRaw fee body
    pure body

-- | Sign a sub-transaction with the wallet key; return the file of the signed sub-transaction.
signSubTransaction
    :: Handle
    -- ^ The handle whose wallet signs.
    -> FilePath
    -- ^ The sub-transaction body.
    -> IO FilePath
signSubTransaction Handle{handleNode, handleWallet} body = do
    let signed = body -<.> "signed"
    runCardanoCli handleNode
        [ "dijkstra", "sub-transaction", "sign"
        , "--sub-tx-file", body
        , "--signing-key-file", walletSigningKey handleWallet
        , "--out-file", signed
        ]
    pure signed

-- | Sign a transaction, submit it, and return its id.
submit
    :: Handle
    -- ^ The handle to submit with.
    -> FilePath
    -- ^ The transaction body.
    -> [FilePath]
    -- ^ The signing keys.
    -> IO Text
submit Handle{handleNode} body signingKeys = do
    let signed = body -<.> "signed"
    runCardanoCli handleNode $
        ["dijkstra", "transaction", "sign", "--tx-body-file", body]
            <> concat [["--signing-key-file", key] | key <- signingKeys]
            <> testnetMagic handleNode
            <> ["--out-file", signed]
    runCardanoCli handleNode $
        ["dijkstra", "transaction", "submit", "--tx-file", signed] <> testnetMagic handleNode
    transactionId handleNode signed

-- | Wait until the node has every output unspent.
waitForUnspent
    :: Handle
    -- ^ The handle whose node to query.
    -> [TxIn]
    -- ^ The outputs to wait for.
    -> IO ()
waitForUnspent Handle{handleNode} outputs =
    poll ("the node to have the outputs " <> T.intercalate ", " references) 60 $ do
        queried <- first (T.show @CardanoCliException) <$> try (queryUtxo handleNode $ txInArgs outputs)
        pure $ do
            utxo <- queried
            let missing = filter (`Map.notMember` utxo) references
            if null missing then Right () else Left $ "missing " <> T.intercalate ", " missing
  where
    references = T.pack . renderTxIn <$> outputs

-- | An output of the lovelace to the wallet.
pay
    :: Handle
    -- ^ The handle whose wallet receives the output.
    -> Integer
    -- ^ The lovelace of the output.
    -> [String]
pay Handle{handleWallet} lovelace =
    ["--tx-out", T.unpack (walletAddress handleWallet) <> "+" <> show lovelace]

-- | Write script data to a file, and return its hash as @cardano-cli@ computes it.
writeScriptData
    :: Handle
    -- ^ The handle whose node runs @cardano-cli@.
    -> FilePath
    -- ^ The file to write.
    -> Json.Value
    -- ^ The script data, in the detailed JSON schema.
    -> IO Text
writeScriptData Handle{handleNode} file scriptData = do
    Json.encodeFile file scriptData
    cardanoCliText handleNode ["dijkstra", "transaction", "hash-script-data", "--script-data-file", file]
