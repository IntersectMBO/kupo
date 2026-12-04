-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Hashes and CBOR that the devnet tests compute themselves, on hex-encoded bytes.
module Test.Kupo.Devnet.Cbor
    ( blake2b256
    , auxiliaryDataHash
    , guardScript
    , CborException (..)
    ) where

import Prelude

import Cardano.Crypto.Hash
    ( Blake2b_256
    , hashToTextAsHex
    , hashWith
    )
import Control.Exception.Safe
    ( Exception
    , throwIO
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

import qualified Codec.CBOR.Encoding as CBOR
import qualified Codec.CBOR.Read as CBOR
import qualified Codec.CBOR.Term as CBOR
import qualified Codec.CBOR.Write as CBOR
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

decodeHex :: Text -> IO ByteString
decodeHex hex =
    either (throwIO . HexDecodeError hex) pure . decodeBase16Untyped $ T.encodeUtf8 hex

encodeHex :: ByteString -> Text
encodeHex = extractBase16 . encodeBase16

data CborException
    = HexDecodeError Text Text
    -- ^ The text that is not hex, and the decoding error.
    | CborDecodeError String
    -- ^ Why the bytes are not the expected CBOR.
    deriving (Show)

instance Exception CborException
