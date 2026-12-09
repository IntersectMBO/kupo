-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | The transactions that the devnet tests submit with @cardano-cli@, and what @cardano-cli@ computes about them.
module Test.Kupo.Devnet.Scenario
    ( Scenario (..)
    , ExpectedMetadata (..)
    , Context (..)
    , Funds (..)
    , runScenario
    , expectedSpends
    , requireLoopScript
    , fundsLovelace
    , detailedString
    , ScenarioException (..)
    ) where

import Prelude

import Control.Exception.Safe
    ( Exception
    , throwIO
    )
import Control.Monad
    ( forM
    )
import Data.Aeson
    ( (.=)
    )
import Data.List
    ( sortOn
    )
import Data.Ord
    ( Down (..)
    )
import Data.Text
    ( Text
    )
import GHC.IsList
    ( toList
    )
import System.Directory
    ( createDirectory
    )
import System.Environment
    ( lookupEnv
    )
import System.FilePath
    ( (</>)
    )
import Test.Kupo.Devnet.CardanoCli
    ( ProtocolParameters (..)
    , TxIn (..)
    , cardanoCliText
    , queryProtocolParameters
    , queryUtxo
    , readCborHex
    , renderTxIn
    , runCardanoCli
    , subTransactionId
    , testnetMagic
    , txInArgs
    , writeTextEnvelope
    )
import Test.Kupo.Devnet.Cbor
    ( auxiliaryDataHash
    , guardScript
    )
import Test.Kupo.Devnet.Environment
    ( Devnet (..)
    , Wallet (..)
    )
import Test.Kupo.Devnet.KupoApi
    ( Spender (..)
    )
import Test.Kupo.Devnet.Transaction
    ( Handle (..)
    , build
    , buildAndSubmit
    , buildRawWithFee
    , pay
    , signSubTransaction
    , submit
    , waitForUnspent
    , writeScriptData
    )

import qualified Data.Aeson as Json
import qualified Data.Text as T

-- | The ids of the transactions that the scenario submits, and what @cardano-cli@ computes about them.
data Scenario = Scenario
    { split :: Text
    -- ^ Splits the genesis funds into one output per 'Funds', and the change.
    , registration :: Text
    -- ^ Registers a stake key.
    , topLevel :: Text
    -- ^ Embeds 'subTransaction'; both carry metadata.
    , subTransaction :: Text
    -- ^ Outputs an inline datum, a datum hash with the datum in its witnesses, the guard script as a reference script, and the change.
    , pairTopLevel :: Text
    -- ^ Embeds the 'pairSubTransactions'.
    , pairSubTransactions :: [(Text, TxIn)]
    -- ^ Two sub-transactions with two outputs each, and the output that each spends, in their order in 'pairTopLevel'.
    , subTransactionSpend :: Text
    -- ^ Spends outputs 3 and 0 of 'subTransaction'.
    , lock :: Text
    -- ^ Outputs funds at the LoopV4 script address with an inline datum, LoopV4 as a reference script, and the change.
    , unlock :: Text
    -- ^ Spends the locked funds through the LoopV4 reference script.
    , directDeposit :: Text
    -- ^ Deposits to the account of the registered stake key.
    , balanceInterval :: Text
    -- ^ Requires the account balance that 'directDeposit' leaves.
    , inlineDatumHash :: Text
    -- ^ The hash of the inline datum of 'subTransaction'.
    , embeddedDatumHash :: Text
    -- ^ The hash of the datum that 'subTransaction' carries in its witnesses.
    , lockDatumHash :: Text
    -- ^ The hash of the inline datum of 'lock'.
    , redeemerHash :: Text
    -- ^ The hash of the redeemer that 'unlock' gives LoopV4.
    , guardScriptHash :: Text
    -- ^ The hash of the guard script.
    , guardScriptCbor :: Text
    -- ^ The @cborHex@ of the guard script envelope.
    , loopScriptHash :: Text
    -- ^ The hash of the LoopV4 script.
    , loopScriptCbor :: Text
    -- ^ The @cborHex@ of the LoopV4 envelope.
    , loopScriptAddress :: Text
    -- ^ The address of the LoopV4 script.
    , topLevelMetadata :: ExpectedMetadata
    -- ^ The metadata of 'topLevel'.
    , subTransactionMetadata :: ExpectedMetadata
    -- ^ The metadata of 'subTransaction'.
    , scenarioContext :: Context
    -- ^ The handle and the files of the scenario.
    , scenarioKeyHash :: Text
    -- ^ The hash of the wallet key, in hex.
    , scenarioFunds :: Funds -> TxIn
    -- ^ The outputs of 'split'.
    }

-- | The metadata that a transaction carries.
data ExpectedMetadata = ExpectedMetadata
    { expectedAuxiliaryDataHash :: Text
    -- ^ The auxiliary data hash in the transaction body.
    , expectedSchema :: Json.Value
    -- ^ The metadata that the transaction was built from, in the detailed JSON schema.
    }

-- | Submit the transactions of the scenario, each once the node has its inputs.
-- The LoopV4 script comes from the file that 'requireLoopScript' names.
runScenario
    :: Devnet
    -- ^ The devnet to submit the transactions to.
    -> IO Scenario
runScenario Devnet{node, wallet, workDir} = do
    let dir = workDir </> "scenario"
        file = (dir </>)
        handle = Handle{handleNode = node, handleDir = dir, handleWallet = wallet}
    createDirectory dir
    loopScriptFile <- requireLoopScript
    let context = Context
            { handle
            , protocolParametersFile = file "protocol-parameters.json"
            , inlineDatumFile = file "inline-datum.json"
            , embeddedDatumFile = file "embedded-datum.json"
            , lockDatumFile = file "lock-datum.json"
            , guardScriptFile = file "guard.script"
            , loopScriptFile
            , topLevelMetadataFile = file "top-level-metadata.json"
            , subTransactionMetadataFile = file "sub-transaction-metadata.json"
            , canonicalMetadataFile = file "canonical-metadata.cbor"
            }
    runCardanoCli node $
        ["dijkstra", "query", "protocol-parameters", "--out-file", protocolParametersFile context]
            <> testnetMagic node

    inlineDatumHash <- writeScriptData handle (inlineDatumFile context) inlineDatum
    embeddedDatumHash <- writeScriptData handle (embeddedDatumFile context) embeddedDatum
    lockDatumHash <- writeScriptData handle (lockDatumFile context) lockDatum
    redeemerHash <- cardanoCliText node
        ["dijkstra", "transaction", "hash-script-data", "--script-data-value", show loopRedeemer]
    keyHash <- cardanoCliText node
        ["dijkstra", "address", "key-hash", "--payment-verification-key-file", walletVerificationKey wallet]
    guardScriptCbor <- guardScript keyHash
    writeTextEnvelope (guardScriptFile context) "SimpleScript" guardScriptCbor
    guardScriptHash <- cardanoCliText node
        ["dijkstra", "transaction", "policyid", "--script-file", guardScriptFile context]
    loopScriptCbor <- readCborHex loopScriptFile
    loopScriptHash <- cardanoCliText node ["hash", "script", "--script-file", loopScriptFile]
    loopScriptAddress <- cardanoCliText node $
        ["dijkstra", "address", "build", "--payment-script-file", loopScriptFile] <> testnetMagic node
    Json.encodeFile (topLevelMetadataFile context) topLevelMetadataJson
    Json.encodeFile (subTransactionMetadataFile context) subTransactionMetadataJson

    split <- splitGenesisFunds handle
    let funds = fundsOf split
    (registration, stakeAddress) <- registerStakeKey handle $ funds RegistrationFunds
    (topLevel, subTransaction) <-
        submitSubTransaction context (funds SubTransactionFunds) (funds TopLevelFunds)
    (pairTopLevel, pairSubTransactions) <-
        submitSubTransactionPair context (funds PairFirstFunds) (funds PairSecondFunds) (funds PairTopLevelFunds)
    subTransactionSpend <- spendSubTransactionOutputs handle subTransaction
    (lock, unlock) <- lockAndUnlock context loopScriptAddress $ funds LockFunds
    (directDeposit, balanceInterval) <-
        depositAndRequireBalance handle stakeAddress (TxIn registration 0) (funds DirectDepositFunds)

    topLevelAuxiliaryDataHash <- auxiliaryDataHash =<< readCborHex (file "top-level.signed")
    subTransactionAuxiliaryDataHash <- auxiliaryDataHash =<< readCborHex (file "sub-transaction.tx")
    pure Scenario
        { split
        , registration
        , topLevel
        , subTransaction
        , pairTopLevel
        , pairSubTransactions
        , subTransactionSpend
        , lock
        , unlock
        , directDeposit
        , balanceInterval
        , inlineDatumHash
        , embeddedDatumHash
        , lockDatumHash
        , redeemerHash
        , guardScriptHash
        , guardScriptCbor
        , loopScriptHash
        , loopScriptCbor
        , loopScriptAddress
        , topLevelMetadata = ExpectedMetadata topLevelAuxiliaryDataHash topLevelMetadataJson
        , subTransactionMetadata = ExpectedMetadata subTransactionAuxiliaryDataHash subTransactionMetadataJson
        , scenarioContext = context
        , scenarioKeyHash = keyHash
        , scenarioFunds = funds
        }

-- | Every output that the scenario spends, with the transaction that spends it.
expectedSpends :: Scenario -> [(TxIn, Spender)]
expectedSpends Scenario
    { split
    , registration
    , topLevel
    , subTransaction
    , pairTopLevel
    , pairSubTransactions
    , subTransactionSpend
    , lock
    , unlock
    , directDeposit
    , balanceInterval
    } =
    [ (funds RegistrationFunds, Spender registration Nothing 0)
    , (funds SubTransactionFunds, Spender subTransaction (Just topLevel) 0)
    , (funds TopLevelFunds, Spender topLevel Nothing 0)
    , (funds PairTopLevelFunds, Spender pairTopLevel Nothing 0)
    , (funds LockFunds, Spender lock Nothing 0)
    , (funds DirectDepositFunds, Spender directDeposit Nothing 0)
    -- The inputs of a transaction are ordered by output reference.
    , (TxIn subTransaction 0, Spender subTransactionSpend Nothing 0)
    , (TxIn subTransaction 3, Spender subTransactionSpend Nothing 1)
    , (TxIn lock 0, Spender unlock Nothing 0)
    , (TxIn directDeposit 0, Spender balanceInterval Nothing 0)
    ]
        <> [(input, Spender subId (Just pairTopLevel) 0) | (subId, input) <- pairSubTransactions]
  where
    funds = fundsOf split

-- | The file of the LoopV4 script, which an environment variable names.
-- Throw 'EnvironmentVariableNotSet' when the variable is not set.
requireLoopScript :: IO FilePath
requireLoopScript =
    lookupEnv loopScriptVariable >>= maybe (throwIO $ EnvironmentVariableNotSet loopScriptVariable) pure

-- | The environment variable that names the file of the LoopV4 script.
loopScriptVariable :: String
loopScriptVariable = "KUPO_DEVNET_LOOP_V4_SCRIPT"

-- | What the transactions of the scenario need.
data Context = Context
    { handle :: Handle
    -- ^ Builds, signs and submits the transactions.
    , protocolParametersFile :: FilePath
    , inlineDatumFile :: FilePath
    , embeddedDatumFile :: FilePath
    , lockDatumFile :: FilePath
    , guardScriptFile :: FilePath
    , loopScriptFile :: FilePath
    , topLevelMetadataFile :: FilePath
    , subTransactionMetadataFile :: FilePath
    , canonicalMetadataFile :: FilePath
    -- ^ The canonical metadata, for @--metadata-cbor-file@.
    }

-- | What each output of the split transaction funds, in output order.
data Funds
    = RegistrationFunds
    | SubTransactionFunds
    | TopLevelFunds
    | PairFirstFunds
    | PairSecondFunds
    | PairTopLevelFunds
    | LockFunds
    | DirectDepositFunds
    | WitnessScriptFunds
    | PlainMetadataFunds
    | IndefiniteMetadataFunds
    | NonMinimalLabelMetadataFunds
    | ReferenceScriptFunds
    | SplicedSubTransactionFunds
    | SplicedTopLevelFunds
    deriving (Bounded, Enum)

fundsOf :: Text -> Funds -> TxIn
fundsOf split = TxIn split . fromIntegral . fromEnum

-- | The lovelace in each output of the split transaction.
fundsLovelace :: Integer
fundsLovelace = 100_000_000_000

-- | Split the genesis funds of the wallet into one output per 'Funds', and the change.
splitGenesisFunds
    :: Handle
    -- ^ The handle whose wallet holds the genesis funds.
    -> IO Text
splitGenesisFunds handle@Handle{handleNode, handleWallet = Wallet{walletAddress}} = do
    utxo <- queryUtxo handleNode ["--address", T.unpack walletAddress]
    genesisFunds <- case sortOn (Down . snd) $ toList utxo of
        (output, _) : _ -> pure output
        [] -> throwIO $ WalletWithoutFunds walletAddress
    buildAndSubmit handle "split" $
        ["--tx-in", T.unpack genesisFunds]
            <> concat [pay handle fundsLovelace | _ <- [minBound .. maxBound :: Funds]]

-- | Register a new stake key, with the deposit that the protocol parameters ask for.
-- Return the transaction id and the stake address.
registerStakeKey
    :: Handle
    -- ^ The handle to submit with.
    -> TxIn
    -- ^ The output that funds the registration.
    -> IO (Text, Text)
registerStakeKey handle@Handle{handleNode, handleDir, handleWallet} funds = do
    let verificationKey = handleDir </> "stake.vkey"
        signingKey = handleDir </> "stake.skey"
        certificate = handleDir </> "stake-registration.cert"
    runCardanoCli handleNode
        [ "dijkstra", "stake-address", "key-gen"
        , "--verification-key-file", verificationKey
        , "--signing-key-file", signingKey
        ]
    stakeAddress <- cardanoCliText handleNode $
        ["dijkstra", "stake-address", "build", "--stake-verification-key-file", verificationKey]
            <> testnetMagic handleNode
    ProtocolParameters{stakeAddressDeposit} <- queryProtocolParameters handleNode
    runCardanoCli handleNode
        [ "dijkstra", "stake-address", "registration-certificate"
        , "--stake-verification-key-file", verificationKey
        , "--key-reg-deposit-amt", show stakeAddressDeposit
        , "--out-file", certificate
        ]
    waitForUnspent handle [funds]
    body <- build handle "registration"
        ["--tx-in", renderTxIn funds, "--certificate-file", certificate, "--witness-override", "2"]
    registration <- submit handle body [walletSigningKey handleWallet, signingKey]
    pure (registration, stakeAddress)

-- | Submit a top-level transaction that embeds a signed sub-transaction.
-- Return the ids of both.
submitSubTransaction
    :: Context
    -- ^ The handle and the files of the scenario.
    -> TxIn
    -- ^ The output that funds the sub-transaction.
    -> TxIn
    -- ^ The output that funds the top-level transaction.
    -> IO (Text, Text)
submitSubTransaction context subTransactionFunds topLevelFunds = do
    let Context
            { handle
            , protocolParametersFile
            , inlineDatumFile
            , embeddedDatumFile
            , guardScriptFile
            , topLevelMetadataFile
            , subTransactionMetadataFile
            } = context
        Handle{handleNode, handleDir, handleWallet} = handle
        subTransactionBody = handleDir </> "sub-transaction.tx"
    runCardanoCli handleNode $
        ["dijkstra", "sub-transaction", "build-raw", "--tx-in", renderTxIn subTransactionFunds]
            <> pay handle 10_000_000 <> ["--tx-out-inline-datum-file", inlineDatumFile]
            <> pay handle 10_000_000 <> ["--tx-out-datum-embed-file", embeddedDatumFile]
            <> pay handle 30_000_000 <> ["--tx-out-reference-script-file", guardScriptFile]
            <> pay handle (fundsLovelace - 50_000_000)
            <> [ "--json-metadata-detailed-schema"
               , "--metadata-json-file", subTransactionMetadataFile
               -- The embedded datum needs the cost models, for the script integrity hash.
               , "--protocol-params-file", protocolParametersFile
               , "--out-file", subTransactionBody
               ]
    subTransaction <- subTransactionId handleNode subTransactionBody
    signedSubTransaction <- signSubTransaction handle subTransactionBody
    waitForUnspent handle [subTransactionFunds, topLevelFunds]
    body <- buildRawWithFee handle protocolParametersFile "top-level" $ \fee ->
        ["--tx-in", renderTxIn topLevelFunds]
            <> pay handle (fundsLovelace - fee)
            <> [ "--json-metadata-detailed-schema"
               , "--metadata-json-file", topLevelMetadataFile
               , "--signed-sub-tx-file", signedSubTransaction
               ]
    topLevel <- submit handle body [walletSigningKey handleWallet]
    pure (topLevel, subTransaction)

-- | Submit a top-level transaction that embeds two signed sub-transactions.
-- Return the id of the top-level transaction, and the sub-transactions with the output each spends, in their order in it.
submitSubTransactionPair
    :: Context
    -- ^ The handle and the files of the scenario.
    -> TxIn
    -- ^ The output that funds the first sub-transaction.
    -> TxIn
    -- ^ The output that funds the second sub-transaction.
    -> TxIn
    -- ^ The output that funds the top-level transaction.
    -> IO (Text, [(Text, TxIn)])
submitSubTransactionPair Context{handle, protocolParametersFile} firstFunds secondFunds topLevelFunds = do
    let Handle{handleNode, handleDir, handleWallet} = handle
    subTransactions <- forM [("pair-first", firstFunds, 60_000_000_000), ("pair-second", secondFunds, 70_000_000_000)] $
        \(name, funds, lovelace) -> do
            let body = handleDir </> name <> ".tx"
            runCardanoCli handleNode $
                ["dijkstra", "sub-transaction", "build-raw", "--tx-in", renderTxIn funds]
                    <> pay handle lovelace
                    <> pay handle (fundsLovelace - lovelace)
                    <> ["--out-file", body]
            subId <- subTransactionId handleNode body
            signed <- signSubTransaction handle body
            pure (subId, funds, signed)
    -- Kupo numbers sub-transactions by their order in the transaction: make it differ from the order of their ids.
    let ordered = sortOn (\(subId, _, _) -> Down subId) subTransactions
    waitForUnspent handle [firstFunds, secondFunds, topLevelFunds]
    body <- buildRawWithFee handle protocolParametersFile "pair-top-level" $ \fee ->
        ["--tx-in", renderTxIn topLevelFunds]
            <> pay handle (fundsLovelace - fee)
            <> concat [["--signed-sub-tx-file", signed] | (_, _, signed) <- ordered]
    pairTopLevel <- submit handle body [walletSigningKey handleWallet]
    pure (pairTopLevel, [(subId, funds) | (subId, funds, _) <- ordered])

-- | Spend two outputs of a sub-transaction with a plain top-level transaction.
spendSubTransactionOutputs
    :: Handle
    -- ^ The handle to submit with.
    -> Text
    -- ^ The id of the sub-transaction.
    -> IO Text
spendSubTransactionOutputs handle subTransaction = do
    let outputs = [TxIn subTransaction 3, TxIn subTransaction 0]
    waitForUnspent handle outputs
    buildAndSubmit handle "sub-transaction-spend" $
        txInArgs outputs <> pay handle 5_000_000

-- | Lock funds at the LoopV4 script address next to an output that holds LoopV4 as a reference script,
-- then spend the locked funds through that reference script.
-- Return the ids of both transactions.
lockAndUnlock
    :: Context
    -- ^ The handle and the files of the scenario.
    -> Text
    -- ^ The address of the LoopV4 script.
    -> TxIn
    -- ^ The output that funds the lock.
    -> IO (Text, Text)
lockAndUnlock Context{handle, lockDatumFile, loopScriptFile} loopScriptAddress funds = do
    waitForUnspent handle [funds]
    lock <- buildAndSubmit handle "lock" $
        [ "--tx-in", renderTxIn funds
        , "--tx-out", T.unpack loopScriptAddress <> "+20000000"
        , "--tx-out-inline-datum-file", lockDatumFile
        ]
            <> pay handle 30_000_000 <> ["--tx-out-reference-script-file", loopScriptFile]
    let locked = TxIn lock 0
        reference = TxIn lock 1
        change = TxIn lock 2
    waitForUnspent handle [locked, reference, change]
    unlock <- buildAndSubmit handle "unlock"
        [ "--tx-in", renderTxIn locked
        , "--spending-tx-in-reference", renderTxIn reference
        , "--spending-plutus-script-v4"
        , "--spending-reference-tx-in-inline-datum-present"
        , "--spending-reference-tx-in-redeemer-value", show loopRedeemer
        , "--tx-in", renderTxIn change
        , "--tx-in-collateral", renderTxIn change
        ]
    pure (lock, unlock)

-- | The redeemer that LoopV4 accepts without looping.
loopRedeemer :: Integer
loopRedeemer = 1_000_000

-- | Deposit to the account of a registered stake key, then require the balance that the deposit leaves.
-- Return the ids of both transactions.
depositAndRequireBalance
    :: Handle
    -- ^ The handle to submit with.
    -> Text
    -- ^ The stake address of the account.
    -> TxIn
    -- ^ An output of the registration of the stake key.
    -> TxIn
    -- ^ The output that funds the deposit.
    -> IO (Text, Text)
depositAndRequireBalance handle stakeAddress registered funds = do
    -- The account exists once the registration has an output.
    waitForUnspent handle [registered, funds]
    directDeposit <- buildAndSubmit handle "direct-deposit"
        ["--tx-in", renderTxIn funds, "--direct-deposit", T.unpack stakeAddress <> "+" <> show deposit]
    let deposited = TxIn directDeposit 0
    waitForUnspent handle [deposited]
    -- The stake key delegates to no pool, so the balance stays at the deposit.
    balanceInterval <- buildAndSubmit handle "balance-interval"
        [ "--tx-in", renderTxIn deposited
        , "--account-balance-interval", T.unpack stakeAddress <> ">=" <> show deposit <> ",<" <> show (deposit + 1)
        ]
    pure (directDeposit, balanceInterval)
  where
    deposit = 7_000_000 :: Integer

--
-- Script data and metadata, in the detailed JSON schema of cardano-cli
--

inlineDatum :: Json.Value
inlineDatum = detailedConstructor 0 [detailedInt 42, detailedBytes "6b75706f"]

embeddedDatum :: Json.Value
embeddedDatum = detailedConstructor 1 [detailedInt 31, detailedList [detailedInt 1, detailedInt 2]]

lockDatum :: Json.Value
lockDatum = detailedInt 0

topLevelMetadataJson :: Json.Value
topLevelMetadataJson = Json.object
    [ "1032" .= detailedMap
        [ (detailedString "case", detailedString "top-level metadata")
        , (detailedString "issue", detailedInt 31)
        ]
    ]

subTransactionMetadataJson :: Json.Value
subTransactionMetadataJson = Json.object
    [ "1031" .= detailedMap [(detailedString "case", detailedString "sub-transaction metadata")]
    ]

detailedConstructor :: Int -> [Json.Value] -> Json.Value
detailedConstructor index fields = Json.object ["constructor" .= index, "fields" .= fields]

detailedInt :: Int -> Json.Value
detailedInt value = Json.object ["int" .= value]

detailedBytes :: Text -> Json.Value
detailedBytes hex = Json.object ["bytes" .= hex]

detailedString :: Text -> Json.Value
detailedString value = Json.object ["string" .= value]

detailedList :: [Json.Value] -> Json.Value
detailedList values = Json.object ["list" .= values]

detailedMap :: [(Json.Value, Json.Value)] -> Json.Value
detailedMap entries = Json.object ["map" .= [Json.object ["k" .= key, "v" .= value] | (key, value) <- entries]]

data ScenarioException
    = WalletWithoutFunds Text
    -- ^ The address of a wallet that holds no output.
    | EnvironmentVariableNotSet String
    -- ^ A variable that the tests need and the environment does not set.
    deriving (Show)

instance Exception ScenarioException
