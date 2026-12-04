-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Hashes and CBOR that the devnet tests compute themselves, on hex-encoded bytes.
module Test.Kupo.Devnet.Cbor
    ( blake2b256
    , auxiliaryDataHash
    , guardScript
    , NativeScript (..)
    , nativeScript
    , array
    , indefiniteArray
    , nonMinimalWord8
    , nonMinimalWord32
    , toCborHex
    , writeCborFile
    , decodeHex
    , encodeHex
    , CborException (..)
    ) where

import Prelude

import Cardano.Crypto.Hash
    ( Blake2b_224
    , Blake2b_256
    , hashToTextAsHex
    , hashWith
    )
import Control.Exception.Safe
    ( Exception
    , MonadThrow
    , throwIO
    , throwM
    )
import Data.Base16.Types
    ( extractBase16
    )
import Data.Bifunctor
    ( first
    )
import Data.ByteString
    ( ByteString
    )
import Data.ByteString.Base16
    ( decodeBase16Untyped
    , encodeBase16
    )
import Data.Text
    ( Text
    )
import Data.Word
    ( Word32
    , Word8
    )

import qualified Codec.CBOR.Encoding as CBOR
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Term as CBOR
import qualified Codec.CBOR.Write as CBOR
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as T

-- | The blake2b-256 hash of bytes, both in hex.
blake2b256
    :: Text
    -- ^ The bytes to hash, in hex.
    -> IO Text
blake2b256 hex =
    hashToTextAsHex . hashWith @Blake2b_256 id <$> decodeHex hex

-- | The auxiliary data hash (key 7) in the body of a transaction or a sub-transaction.
auxiliaryDataHash
    :: Text
    -- ^ The transaction or sub-transaction in CBOR, in hex.
    -> IO Text
auxiliaryDataHash hex = do
    bytes <- decodeHex hex
    either (throwIO . CborDecodeError) (pure . encodeHex) $ do
        (_, term) <- first show . CBOR.deserialiseFromBytes CBOR.decodeTerm $ BL.fromStrict bytes
        transactionBody term >>= bytesAt 7
  where
    -- Transactions and sub-transactions are both [body, witnesses, auxiliary data].
    transactionBody = \case
        CBOR.TList (CBOR.TMap body : _) -> Right body
        _ -> Left "not a transaction"

    bytesAt key fields =
        case [value | (CBOR.TInt k, CBOR.TBytes value) <- fields, k == key] of
            [value] -> Right value
            _ -> Left $ "no bytes at key " <> show key <> " of the transaction body"

-- | A native script that needs both the signature of a key and the key as a guard, in CBOR, in hex.
guardScript
    :: Text
    -- ^ The key hash, in hex.
    -> IO Text
guardScript keyHashHex = do
    keyHash <- decodeHex keyHashHex
    let signature = CBOR.encodeListLen 2 <> CBOR.encodeWord 0 <> CBOR.encodeBytes keyHash
        keyCredential = CBOR.encodeListLen 2 <> CBOR.encodeWord 0 <> CBOR.encodeBytes keyHash
        guard = CBOR.encodeListLen 2 <> CBOR.encodeWord 6 <> keyCredential
        allOf = CBOR.encodeListLen 2 <> CBOR.encodeWord 1 <> CBOR.encodeListLen 2 <> signature <> guard
    pure . encodeHex $ CBOR.toStrictByteString allOf

-- | A native script in CBOR and its hash, both in hex.
data NativeScript = NativeScript
    { nativeScriptCbor :: Text
    -- ^ The script in CBOR, in hex.
    , nativeScriptHash :: Text
    -- ^ The blake2b-224 hash of a 0 byte and the script, as the ledger computes it from the bytes on chain.
    } deriving (Eq, Show)

-- | A native script with the bytes of an encoding, canonical or not.
nativeScript
    :: CBOR.Encoding
    -- ^ The script.
    -> NativeScript
nativeScript encoding = NativeScript
    { nativeScriptCbor = encodeHex bytes
    , nativeScriptHash = hashToTextAsHex . hashWith @Blake2b_224 id $ BS.cons 0 bytes
    }
  where
    bytes = CBOR.toStrictByteString encoding

-- | An array with its length up front, as canonical CBOR writes it.
array :: [CBOR.Encoding] -> CBOR.Encoding
array items = CBOR.encodeListLen (fromIntegral $ length items) <> mconcat items

-- | An array of indefinite length, which canonical CBOR does not allow.
indefiniteArray :: [CBOR.Encoding] -> CBOR.Encoding
indefiniteArray items = CBOR.encodeListLenIndef <> mconcat items <> CBOR.encodeBreak

-- | An unsigned integer below 24 in two bytes, where canonical CBOR writes one.
-- Throw 'NotBelow24' for 24 or more, whose two-byte encoding is canonical.
nonMinimalWord8 :: MonadThrow m => Word8 -> m CBOR.Encoding
nonMinimalWord8 n
    | n >= 24 = throwM $ NotBelow24 n
    | otherwise = pure . CBOR.encodePreEncoded $ BS.pack [0x18, n]

-- | An unsigned integer in five bytes, where canonical CBOR writes three or fewer below 65536.
nonMinimalWord32 :: Word32 -> CBOR.Encoding
nonMinimalWord32 n =
    CBOR.encodePreEncoded . BL.toStrict . Builder.toLazyByteString $ Builder.word8 0x1a <> Builder.word32BE n

-- | The bytes of an encoding, in hex.
toCborHex :: CBOR.Encoding -> Text
toCborHex = encodeHex . CBOR.toStrictByteString

-- | Write the bytes of an encoding to a file, as they are.
writeCborFile
    :: FilePath
    -- ^ The file to write.
    -> CBOR.Encoding
    -- ^ What to write.
    -> IO ()
writeCborFile file = BS.writeFile file . CBOR.toStrictByteString

-- | Decode bytes from hex.
decodeHex :: Text -> IO ByteString
decodeHex hex =
    either (throwIO . HexDecodeError hex) pure . decodeBase16Untyped $ T.encodeUtf8 hex

-- | Encode bytes in hex.
encodeHex :: ByteString -> Text
encodeHex = extractBase16 . encodeBase16

data CborException
    = HexDecodeError Text Text
    -- ^ The text that is not hex, and the decoding error.
    | CborDecodeError String
    -- ^ Why the bytes are not the expected CBOR.
    | NotBelow24 Word8
    -- ^ An integer that 'nonMinimalWord8' cannot write in a non-minimal way.
    deriving (Show)

instance Exception CborException
