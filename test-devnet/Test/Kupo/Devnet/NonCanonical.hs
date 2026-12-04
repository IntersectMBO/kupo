-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Transactions that put native scripts and metadata on chain in encodings that @cardano-cli@ would not write.
module Test.Kupo.Devnet.NonCanonical
    ( NonCanonical (..)
    , SplicedMetadata (..)
    , submitNonCanonical
    , splicedMetadataSchema
    , assetNameHex
    , NonCanonicalException (..)
    ) where

import Prelude

import Cardano.Crypto.Hash
    ( Blake2b_256
    , hashToBytes
    , hashWith
    )
import Control.Exception.Safe
    ( Exception
    , throwIO
    )
import Control.Monad
    ( foldM
    , forM
    , forM_
    , unless
    , when
    , (>=>)
    )
import Data.Aeson
    ( (.=)
    )
import Data.Bifunctor
    ( bimap
    )
import Data.ByteString
    ( ByteString
    )
import Data.Text
    ( Text
    )
import System.FilePath
    ( (-<.>)
    , (</>)
    )
import Test.Kupo.Devnet.CardanoCli
    ( TxIn (..)
    , cardanoCliText
    , editCborHex
    , readCborHex
    , renderTxIn
    , runCardanoCli
    , subTransactionId
    , testnetMagic
    , transactionId
    , writeTextEnvelope
    )
import Test.Kupo.Devnet.Cbor
    ( NativeScript (..)
    , array
    , auxiliaryDataHash
    , decodeHex
    , encodeHex
    , indefiniteArray
    , nativeScript
    , nonMinimalWord32
    , nonMinimalWord8
    , toCborHex
    , writeCborFile
    )
import Test.Kupo.Devnet.Environment
    ( Wallet (..)
    )
import Test.Kupo.Devnet.Scenario
    ( Context (..)
    , Funds (..)
    , detailedString
    , fundsLovelace
    )
import Test.Kupo.Devnet.Transaction
    ( Handle (..)
    , buildRawWithFee
    , pay
    , signSubTransaction
    , submit
    , waitForUnspent
    )

import qualified Codec.CBOR.Encoding as CBOR
import qualified Codec.CBOR.Write as CBOR
import qualified Data.Aeson as Json
import qualified Data.ByteString as BS
import qualified Data.Text as T

-- | Transactions that put native scripts and metadata on chain in encodings that @cardano-cli@ would not write.
-- Every native script needs the signature of the wallet key.
data NonCanonical = NonCanonical
    { witnessScriptMintId :: Text
    -- ^ Pays to 'lockingScriptAddress' (output 0), and mints under the 'mintingScripts' (output 1) with them as witnesses.
    , mintingScripts :: [(NativeScript, Integer)]
    -- ^ The minting policies, and the quantity of the asset @6b@ that 'witnessScriptMintId' mints under each.
    , lockingScript :: NativeScript
    -- ^ The script at 'lockingScriptAddress'.
    , lockingScriptAddress :: Text
    -- ^ The address that @cardano-cli@ builds from 'lockingScript'.
    , witnessScriptSpendId :: Text
    -- ^ Spends output 0 of 'witnessScriptMintId', with 'lockingScript' as a witness.
    , splicedMetadata :: [SplicedMetadata]
    -- ^ Auxiliary data that are a plain map, a map of indefinite length, and tag 259 around a label in five bytes.
    , referenceScriptTransactionId :: Text
    -- ^ Outputs each of the 'splicedReferenceScripts' as a reference script.
    , splicedReferenceScripts :: [NativeScript]
    -- ^ The reference scripts of the outputs of 'referenceScriptTransactionId', which end with the change.
    , splicedTopLevelId :: Text
    -- ^ Embeds 'splicedSubTransactionId'.
    , splicedSubTransactionId :: Text
    -- ^ Outputs 'subTransactionReferenceScript' as a reference script, then 3 of the asset @6b@ that it mints under 'subTransactionMintingScript', then the change.
    , subTransactionReferenceScript :: NativeScript
    -- ^ The reference script of output 0 of 'splicedSubTransactionId'.
    , subTransactionMintingScript :: NativeScript
    -- ^ The policy that 'splicedSubTransactionId' mints under.
    , subTransactionSplicedMetadata :: [SplicedMetadata]
    -- ^ The metadata of 'splicedSubTransactionId', a map of indefinite length, and of 'splicedTopLevelId', a plain map.
    }

-- | Metadata that the test spliced into a transaction.
data SplicedMetadata = SplicedMetadata
    { splicedTransactionId :: Text
    -- ^ The transaction that carries the metadata.
    , splicedTopLevelTransactionId :: Maybe Text
    -- ^ The top-level transaction that embeds the transaction, when it is a sub-transaction.
    , splicedAuxiliaryData :: Text
    -- ^ The auxiliary data on chain, in CBOR, in hex.
    , splicedAuxiliaryDataHash :: Text
    -- ^ The auxiliary data hash in the body of the submitted transaction.
    }

-- | Submit transactions that put native scripts and metadata on chain in encodings that @cardano-cli@ would not write.
-- Each transaction spends its own output of the split, so only the spend waits for another transaction.
submitNonCanonical
    :: Context
    -- ^ The handle and the files of the scenario.
    -> Text
    -- ^ The hash of the wallet key, in hex.
    -> (Funds -> TxIn)
    -- ^ The outputs of the split transaction.
    -> IO NonCanonical
submitNonCanonical context@Context{handle, canonicalMetadataFile} keyHash funds = do
    key <- CBOR.encodeBytes <$> decodeHex keyHash
    zero <- nonMinimalWord8 0
    two <- nonMinimalWord8 2
    -- [0, key hash] needs a signature of the key; [1, scripts], [2, scripts] and [3, n, scripts] need all, any or n of the scripts.
    let signature = array [CBOR.encodeWord 0, key]
        lockingScript = nativeScript $ array [CBOR.encodeWord 1, indefiniteArray [signature]]
        mintingScripts =
            [ (nativeScript $ indefiniteArray [CBOR.encodeWord 0, key], 5)
            , (nativeScript $ array [zero, key], 7)
            ]
        -- Each reference script in its canonical encoding, and the encoding that the test splices in.
        referenceScripts = bimap nativeScript nativeScript <$>
            [ (array [CBOR.encodeWord 1, array [signature]], indefiniteArray [CBOR.encodeWord 1, indefiniteArray [signature]])
            , (array [CBOR.encodeWord 2, array [signature]], array [two, array [array [zero, key]]])
            ]
        subTransactionCanonicalScript = nativeScript $ array [CBOR.encodeWord 3, CBOR.encodeWord 1, array [signature]]
        subTransactionReferenceScript =
            nativeScript $ array [CBOR.encodeWord 3, CBOR.encodeWord 1, indefiniteArray [signature]]
        subTransactionMintingScript =
            nativeScript $ indefiniteArray [CBOR.encodeWord 3, CBOR.encodeWord 1, array [signature]]
    writeCborFile canonicalMetadataFile canonicalMetadata
    waitForUnspent handle $ funds <$> [WitnessScriptFunds ..]
    WitnessScriptMint{witnessMintId, witnessMintScriptFile, witnessMintScriptAddress} <-
        mintWithWitnessScripts context mintingScripts lockingScript $ funds WitnessScriptFunds
    splicedMetadata <- forM
        [ (PlainMetadataFunds, "plain-metadata", plainMetadata)
        , (IndefiniteMetadataFunds, "indefinite-metadata", indefiniteMetadata)
        , (NonMinimalLabelMetadataFunds, "non-minimal-label-metadata", nonMinimalLabelMetadata)
        ] $ \(source, name, auxiliaryData) ->
            submitSplicedMetadata context name (toCborHex auxiliaryData) $ funds source
    referenceScriptTransactionId <- submitSplicedReferenceScripts context referenceScripts $ funds ReferenceScriptFunds
    SubmittedSubTransaction{submittedTopLevelId, submittedSubTransactionId, submittedMetadata} <-
        submitSplicedSubTransaction context (subTransactionCanonicalScript, subTransactionReferenceScript)
            subTransactionMintingScript (funds SplicedSubTransactionFunds) (funds SplicedTopLevelFunds)
    witnessScriptSpendId <- spendWithWitnessScript context witnessMintScriptFile $ TxIn witnessMintId 0
    pure NonCanonical
        { witnessScriptMintId = witnessMintId
        , mintingScripts
        , lockingScript
        , lockingScriptAddress = witnessMintScriptAddress
        , witnessScriptSpendId
        , splicedMetadata
        , referenceScriptTransactionId
        , splicedReferenceScripts = snd <$> referenceScripts
        , splicedTopLevelId = submittedTopLevelId
        , splicedSubTransactionId = submittedSubTransactionId
        , subTransactionReferenceScript
        , subTransactionMintingScript
        , subTransactionSplicedMetadata = submittedMetadata
        }

-- | The transaction that 'mintWithWitnessScripts' submitted.
data WitnessScriptMint = WitnessScriptMint
    { witnessMintId :: Text
    -- ^ The id of the transaction.
    , witnessMintScriptFile :: FilePath
    -- ^ The file of the script at the address that the transaction pays to.
    , witnessMintScriptAddress :: Text
    -- ^ The address that the transaction pays to.
    }

-- | Pay to the address of a native script, and mint under native policies with their scripts, as they are, as witnesses.
mintWithWitnessScripts
    :: Context
    -- ^ The handle and the files of the scenario.
    -> [(NativeScript, Integer)]
    -- ^ The minting policies, and the quantity of the asset @6b@ to mint under each.
    -> NativeScript
    -- ^ The script at the address to pay to.
    -> TxIn
    -- ^ The output that funds the transaction.
    -> IO WitnessScriptMint
mintWithWitnessScripts Context{handle, protocolParametersFile} policies lockingScript funds = do
    let Handle{handleNode, handleWallet} = handle
    lockingScriptFile <- writeNativeScript handle "locking" lockingScript
    lockingScriptAddress <- cardanoCliText handleNode $
        ["dijkstra", "address", "build", "--payment-script-file", lockingScriptFile] <> testnetMagic handleNode
    policyFiles <- forM (zip [1 :: Int ..] policies) $ \(index, (policy, _)) ->
        writeNativeScript handle ("policy-" <> show index) policy
    let minted = T.unpack $ T.intercalate "+"
            [T.show quantity <> " " <> nativeScriptHash policy <> "." <> assetNameHex | (policy, quantity) <- policies]
    body <- buildRawWithFee handle protocolParametersFile "witness-script-mint" $ \fee ->
        [ "--tx-in", renderTxIn funds
        , "--tx-out", T.unpack lockingScriptAddress <> "+" <> show scriptOutputLovelace
        , "--tx-out"
        , T.unpack (walletAddress handleWallet) <> "+" <> show (fundsLovelace - scriptOutputLovelace - fee) <> "+" <> minted
        , "--mint", minted
        ]
            <> concat [["--mint-script-file", file] | file <- policyFiles]
    mint <- submit handle body [walletSigningKey handleWallet]
    pure WitnessScriptMint
        { witnessMintId = mint
        , witnessMintScriptFile = lockingScriptFile
        , witnessMintScriptAddress = lockingScriptAddress
        }

-- | Submit a transaction whose auxiliary data are the given bytes, spliced in place of what @cardano-cli@ writes for 'canonicalMetadata'.
submitSplicedMetadata
    :: Context
    -- ^ The handle and the files of the scenario.
    -> String
    -- ^ The name of the transaction files.
    -> Text
    -- ^ The auxiliary data to splice in, in CBOR, in hex.
    -> TxIn
    -- ^ The output that funds the transaction.
    -> IO SplicedMetadata
submitSplicedMetadata Context{handle, protocolParametersFile, canonicalMetadataFile} name auxiliaryData funds = do
    let Handle{handleDir} = handle
        body = handleDir </> name <> ".tx"
    canonicalBody <- buildRawWithFee handle protocolParametersFile (name <> "-canonical") $ \fee ->
        ["--tx-in", renderTxIn funds, "--metadata-cbor-file", canonicalMetadataFile] <> pay handle (fundsLovelace - fee)
    editCborHex (spliceAuxiliaryData cardanoCliAuxiliaryData auxiliaryData) canonicalBody body
    (submitted, signedHex) <- submitSpliced handle body [auxiliaryData]
    bodyHash <- auxiliaryDataHash signedHex
    pure SplicedMetadata
        { splicedTransactionId = submitted
        , splicedTopLevelTransactionId = Nothing
        , splicedAuxiliaryData = auxiliaryData
        , splicedAuxiliaryDataHash = bodyHash
        }

-- | Submit a transaction with an output per reference script, each spliced in place of its canonical encoding, and the change.
submitSplicedReferenceScripts
    :: Context
    -- ^ The handle and the files of the scenario.
    -> [(NativeScript, NativeScript)]
    -- ^ Each reference script in its canonical encoding, and the encoding to splice in.
    -> TxIn
    -- ^ The output that funds the transaction.
    -> IO Text
submitSplicedReferenceScripts Context{handle, protocolParametersFile} scripts funds = do
    let Handle{handleDir} = handle
        body = handleDir </> "reference-scripts.tx"
    canonicalFiles <- forM (zip [1 :: Int ..] scripts) $ \(index, (canonical, _)) ->
        writeNativeScript handle ("reference-" <> show index) canonical
    canonicalBody <- buildRawWithFee handle protocolParametersFile "reference-scripts-canonical" $ \fee ->
        ["--tx-in", renderTxIn funds]
            <> concat [pay handle scriptOutputLovelace <> ["--tx-out-reference-script-file", file] | file <- canonicalFiles]
            <> pay handle (fundsLovelace - scriptOutputLovelace * fromIntegral (length scripts) - fee)
    editCborHex (\hex -> foldM (flip spliceReference) hex scripts) canonicalBody body
    fst <$> submitSpliced handle body (nativeScriptCbor . snd <$> scripts)
  where
    spliceReference (canonical, spliced) = spliceReferenceScript (nativeScriptCbor canonical) (nativeScriptCbor spliced)

-- | The transactions that 'submitSplicedSubTransaction' submitted.
data SubmittedSubTransaction = SubmittedSubTransaction
    { submittedTopLevelId :: Text
    -- ^ The id of the top-level transaction.
    , submittedSubTransactionId :: Text
    -- ^ The id of the sub-transaction that the top-level transaction embeds.
    , submittedMetadata :: [SplicedMetadata]
    -- ^ The metadata of the sub-transaction and of the top-level transaction.
    }

-- | Submit a top-level transaction that embeds a signed sub-transaction.
-- The test splices a reference script and metadata into the sub-transaction before it signs it, and other metadata into the top-level transaction.
submitSplicedSubTransaction
    :: Context
    -- ^ The handle and the files of the scenario.
    -> (NativeScript, NativeScript)
    -- ^ The reference script in its canonical encoding, and the encoding to splice in.
    -> NativeScript
    -- ^ The policy that mints 3 of the asset @6b@, with its script, as it is, as a witness.
    -> TxIn
    -- ^ The funds of the sub-transaction.
    -> TxIn
    -- ^ The funds of the top-level transaction.
    -> IO SubmittedSubTransaction
submitSplicedSubTransaction context scripts mintingScript subTransactionFunds topLevelFunds = do
    signed <- signSplicedSubTransaction context scripts mintingScript subTransactionFunds
    submitSplicedTopLevel context signed topLevelFunds

-- | The sub-transaction that 'signSplicedSubTransaction' signed.
data SignedSubTransaction = SignedSubTransaction
    { signedSubTransactionId :: Text
    -- ^ The id of the sub-transaction.
    , signedSubTransactionFile :: FilePath
    -- ^ The file of the signed sub-transaction.
    , signedSubTransactionAuxiliaryDataHash :: Text
    -- ^ The auxiliary data hash in the body of the sub-transaction.
    }

-- | Build a sub-transaction, splice a reference script and metadata into it, and sign it.
signSplicedSubTransaction
    :: Context
    -- ^ The handle and the files of the scenario.
    -> (NativeScript, NativeScript)
    -- ^ The reference script in its canonical encoding, and the encoding to splice in.
    -> NativeScript
    -- ^ The policy that mints 3 of the asset @6b@, with its script, as it is, as a witness.
    -> TxIn
    -- ^ The funds of the sub-transaction.
    -> IO SignedSubTransaction
signSplicedSubTransaction context (canonicalScript, referenceScript) mintingScript funds = do
    let Context{handle, canonicalMetadataFile} = context
        Handle{handleNode, handleDir, handleWallet} = handle
        canonicalSubTransaction = handleDir </> "spliced-sub-transaction-canonical.tx"
        subTransactionBody = handleDir </> "spliced-sub-transaction.tx"
        minted = "3 " <> T.unpack (nativeScriptHash mintingScript) <> "." <> T.unpack assetNameHex
    referenceScriptFile <- writeNativeScript handle "sub-transaction-reference" canonicalScript
    mintingScriptFile <- writeNativeScript handle "sub-transaction-policy" mintingScript
    runCardanoCli handleNode $
        ["dijkstra", "sub-transaction", "build-raw", "--tx-in", renderTxIn funds]
            <> pay handle scriptOutputLovelace <> ["--tx-out-reference-script-file", referenceScriptFile]
            <> ["--tx-out", T.unpack (walletAddress handleWallet) <> "+" <> show scriptOutputLovelace <> "+" <> minted]
            <> pay handle (fundsLovelace - 2 * scriptOutputLovelace)
            <> [ "--mint", minted
               , "--mint-script-file", mintingScriptFile
               , "--metadata-cbor-file", canonicalMetadataFile
               , "--out-file", canonicalSubTransaction
               ]
    editCborHex
        ( spliceAuxiliaryData cardanoCliAuxiliaryData subTransactionAuxiliaryData
            >=> spliceReferenceScript (nativeScriptCbor canonicalScript) (nativeScriptCbor referenceScript)
        )
        canonicalSubTransaction
        subTransactionBody
    subId <- subTransactionId handleNode subTransactionBody
    signedFile <- signSubTransaction handle subTransactionBody
    signedHash <- auxiliaryDataHash =<< readCborHex signedFile
    pure SignedSubTransaction
        { signedSubTransactionId = subId
        , signedSubTransactionFile = signedFile
        , signedSubTransactionAuxiliaryDataHash = signedHash
        }

-- | Build a top-level transaction that embeds a signed sub-transaction, splice metadata into it, and submit it.
submitSplicedTopLevel
    :: Context
    -- ^ The handle and the files of the scenario.
    -> SignedSubTransaction
    -- ^ The sub-transaction to embed.
    -> TxIn
    -- ^ The funds of the top-level transaction.
    -> IO SubmittedSubTransaction
submitSplicedTopLevel Context{handle, protocolParametersFile, canonicalMetadataFile} signed topLevelFunds = do
    let SignedSubTransaction{signedSubTransactionId, signedSubTransactionFile, signedSubTransactionAuxiliaryDataHash} = signed
        Handle{handleDir} = handle
        topLevelBody = handleDir </> "spliced-top-level.tx"
    canonicalTopLevel <- buildRawWithFee handle protocolParametersFile "spliced-top-level-canonical" $ \fee ->
        ["--tx-in", renderTxIn topLevelFunds]
            <> pay handle (fundsLovelace - fee)
            <> ["--metadata-cbor-file", canonicalMetadataFile, "--signed-sub-tx-file", signedSubTransactionFile]
    editCborHex (spliceAuxiliaryData cardanoCliAuxiliaryData topLevelAuxiliaryData) canonicalTopLevel topLevelBody
    (topLevelId, signedHex) <- submitSpliced handle topLevelBody [topLevelAuxiliaryData]
    topLevelHash <- auxiliaryDataHash signedHex
    pure SubmittedSubTransaction
        { submittedTopLevelId = topLevelId
        , submittedSubTransactionId = signedSubTransactionId
        , submittedMetadata =
            [ SplicedMetadata
                { splicedTransactionId = signedSubTransactionId
                , splicedTopLevelTransactionId = Just topLevelId
                , splicedAuxiliaryData = subTransactionAuxiliaryData
                , splicedAuxiliaryDataHash = signedSubTransactionAuxiliaryDataHash
                }
            , SplicedMetadata
                { splicedTransactionId = topLevelId
                , splicedTopLevelTransactionId = Nothing
                , splicedAuxiliaryData = topLevelAuxiliaryData
                , splicedAuxiliaryDataHash = topLevelHash
                }
            ]
        }

-- | The auxiliary data of the sub-transaction that 'submitSplicedSubTransaction' submits.
subTransactionAuxiliaryData :: Text
subTransactionAuxiliaryData = toCborHex indefiniteMetadata

-- | The auxiliary data of the top-level transaction that 'submitSplicedSubTransaction' submits.
topLevelAuxiliaryData :: Text
topLevelAuxiliaryData = toCborHex plainMetadata

-- | Spend an output at the address of a native script, with the script, as it is, as a witness.
spendWithWitnessScript
    :: Context
    -- ^ The handle and the files of the scenario.
    -> FilePath
    -- ^ The file of the script.
    -> TxIn
    -- ^ The output to spend.
    -> IO Text
spendWithWitnessScript Context{handle, protocolParametersFile} scriptFile locked = do
    let Handle{handleWallet} = handle
    waitForUnspent handle [locked]
    body <- buildRawWithFee handle protocolParametersFile "witness-script-spend" $ \fee ->
        ["--tx-in", renderTxIn locked, "--tx-in-script-file", scriptFile] <> pay handle (scriptOutputLovelace - fee)
    submit handle body [walletSigningKey handleWallet]

-- | Sign a transaction whose body the test changed with the wallet key, submit it, and return its id and the signed transaction in hex.
-- Throw 'SignedBodyChanged' if signing changed the body, and 'SplicedBytesMissing' if the signed transaction lacks any of the spliced bytes.
submitSpliced
    :: Handle
    -- ^ The handle to submit with.
    -> FilePath
    -- ^ The body.
    -> [Text]
    -- ^ The spliced bytes, in CBOR, in hex, that the signed transaction must hold.
    -> IO (Text, Text)
submitSpliced handle@Handle{handleNode, handleWallet} body expected = do
    splicedId <- transactionId handleNode body
    submitted <- submit handle body [walletSigningKey handleWallet]
    unless (submitted == splicedId) . throwIO $ SignedBodyChanged body splicedId submitted
    signedHex <- readCborHex (body -<.> "signed")
    signed <- decodeHex signedHex
    forM_ expected $ \fragment -> do
        bytes <- decodeHex fragment
        unless (bytes `BS.isInfixOf` signed) . throwIO $ SplicedBytesMissing body fragment signedHex
    pure (submitted, signedHex)

-- | The lovelace in an output at the address of a native script, or with a reference script.
scriptOutputLovelace :: Integer
scriptOutputLovelace = 30_000_000

-- | Write a native script, with its bytes as they are, to a text envelope; return the file.
writeNativeScript
    :: Handle
    -- ^ The handle whose directory holds the file.
    -> String
    -- ^ The name of the file, without its extension.
    -> NativeScript
    -- ^ The script.
    -> IO FilePath
writeNativeScript Handle{handleDir} name NativeScript{nativeScriptCbor} = do
    let file = handleDir </> name <> ".script"
    writeTextEnvelope file "SimpleScript" nativeScriptCbor
    pure file

-- | The name of every token the test mints, in hex.
assetNameHex :: Text
assetNameHex = "6b"

--
-- Metadata in CBOR, canonical or not
--

-- | @{1001: "abc"}@, as @cardano-cli@ encodes it.
canonicalMetadata :: CBOR.Encoding
canonicalMetadata = CBOR.encodeMapLen 1 <> CBOR.encodeWord 1001 <> CBOR.encodeString "abc"

-- | The auxiliary data that @cardano-cli@ writes for 'canonicalMetadata', in hex.
cardanoCliAuxiliaryData :: Text
cardanoCliAuxiliaryData = toCborHex $ alonzoAuxiliaryData canonicalMetadata

-- | Auxiliary data that are only the metadata, without tag 259.
plainMetadata :: CBOR.Encoding
plainMetadata = canonicalMetadata

-- | Auxiliary data that are only the metadata, as a map of indefinite length.
indefiniteMetadata :: CBOR.Encoding
indefiniteMetadata = CBOR.encodeMapLenIndef <> CBOR.encodeWord 1001 <> CBOR.encodeString "abc" <> CBOR.encodeBreak

-- | Tag 259 around the metadata, with the label in five bytes.
nonMinimalLabelMetadata :: CBOR.Encoding
nonMinimalLabelMetadata = alonzoAuxiliaryData $ CBOR.encodeMapLen 1 <> nonMinimalWord32 1001 <> CBOR.encodeString "abc"

-- | Tag 259 around @{0: metadata}@.
alonzoAuxiliaryData :: CBOR.Encoding -> CBOR.Encoding
alonzoAuxiliaryData metadata = CBOR.encodeTag 259 <> CBOR.encodeMapLen 1 <> CBOR.encodeWord 0 <> metadata

-- | The metadata of every encoding above, in the detailed JSON schema.
splicedMetadataSchema :: Json.Value
splicedMetadataSchema = Json.object ["1001" .= detailedString "abc"]

--
-- Splicing bytes into a transaction
--

-- | Replace the auxiliary data at the end of a transaction or a sub-transaction, and their hash (key 7) in its body.
-- The auxiliary data and their hash must each occur once.
spliceAuxiliaryData
    :: Text
    -- ^ The auxiliary data that the transaction ends with, in CBOR, in hex.
    -> Text
    -- ^ The auxiliary data to put in their place, in CBOR, in hex.
    -> Text
    -- ^ The transaction or sub-transaction in CBOR, in hex.
    -> IO Text
spliceAuxiliaryData = spliceHex replaceAuxiliaryData
  where
    replaceAuxiliaryData current replacement transaction = do
        withoutAuxiliaryData <- maybe (Left $ describeTransaction transaction <> " does not end with " <> show (encodeHex current)) Right $
            BS.stripSuffix current transaction
        when (current `BS.isInfixOf` withoutAuxiliaryData) . Left $
            show (encodeHex current) <> " occurs more than once in " <> describeTransaction transaction
        (<> replacement) <$> replaceOnce (hashField current) (hashField replacement) withoutAuxiliaryData

    hashField auxiliaryData =
        CBOR.toStrictByteString $ CBOR.encodeWord 7 <> CBOR.encodeBytes (hashToBytes $ hashWith @Blake2b_256 id auxiliaryData)

-- | Replace the native reference script of an output (key 3), which @cardano-cli@ writes with the canonical script.
-- The script must occur once as a reference script.
spliceReferenceScript
    :: Text
    -- ^ The reference script in the output, in CBOR, in hex.
    -> Text
    -- ^ The native script to put in its place, in CBOR, in hex.
    -> Text
    -- ^ The transaction or sub-transaction in CBOR, in hex.
    -> IO Text
spliceReferenceScript = spliceHex replaceReferenceScript
  where
    replaceReferenceScript current replacement =
        replaceOnce (referenceScriptField current) (referenceScriptField replacement)

    -- Tag 24 around the bytes of [0, script], where 0 is the language of native scripts.
    referenceScriptField script =
        CBOR.toStrictByteString $ CBOR.encodeWord 3 <> CBOR.encodeTag 24 <> CBOR.encodeBytes (nativeScriptRef script)

    nativeScriptRef script =
        CBOR.toStrictByteString $ CBOR.encodeListLen 2 <> CBOR.encodeWord 0 <> CBOR.encodePreEncoded script

-- | Decode the hex of the bytes to replace, their replacement and a transaction, splice, and encode the result in hex.
-- Throw 'SpliceError' when the splice fails.
spliceHex
    :: (ByteString -> ByteString -> ByteString -> Either String ByteString)
    -- ^ The splice, on the bytes to replace, their replacement and the transaction.
    -> Text
    -- ^ The bytes to replace, in hex.
    -> Text
    -- ^ The bytes to put in their place, in hex.
    -> Text
    -- ^ The transaction or sub-transaction in CBOR, in hex.
    -> IO Text
spliceHex splice currentHex replacementHex transactionHex = do
    result <- splice <$> decodeHex currentHex <*> decodeHex replacementHex <*> decodeHex transactionHex
    either (throwIO . SpliceError) (pure . encodeHex) result

-- | Replace the one occurrence of a byte pattern.
replaceOnce
    :: ByteString
    -- ^ The pattern.
    -> ByteString
    -- ^ Its replacement.
    -> ByteString
    -- ^ The bytes that hold the pattern once.
    -> Either String ByteString
replaceOnce original replacement bytes = do
    let (before, match) = BS.breakSubstring original bytes
    when (BS.null match) . Left $ "no " <> show (encodeHex original) <> " in " <> describeTransaction bytes
    -- Skip one byte so an overlapping second match is found too.
    when (original `BS.isInfixOf` BS.drop 1 match) . Left $
        show (encodeHex original) <> " occurs more than once in " <> describeTransaction bytes
    pure $ before <> replacement <> BS.drop (BS.length original) match

-- | A transaction for an error message: the start of its hex, and its length.
describeTransaction :: ByteString -> String
describeTransaction bytes = "the transaction " <> show (T.take 200 hex) <> " (" <> show (T.length hex) <> " hex characters)"
  where
    hex = encodeHex bytes

data NonCanonicalException
    = SpliceError String
    -- ^ Why the bytes to replace do not occur once in a transaction.
    | SignedBodyChanged FilePath Text Text
    -- ^ A transaction body that the test changed, its id, and the id after @cardano-cli@ signed it.
    | SplicedBytesMissing FilePath Text Text
    -- ^ A transaction body that the test changed, the expected bytes in hex, and the signed transaction in hex.
    deriving (Show)

instance Exception NonCanonicalException
