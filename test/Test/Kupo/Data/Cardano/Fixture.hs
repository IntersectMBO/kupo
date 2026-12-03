-- This Source Code Form is subject to the terms of the Mozilla Public
-- License, v. 2.0. If a copy of the MPL was not distributed with this
-- file, You can obtain one at http://mozilla.org/MPL/2.0/.

-- | Encodings that the ledger accepts but would not produce itself, and assertions that Kupo
-- keeps their on-chain bytes.
module Test.Kupo.Data.Cardano.Fixture
    ( -- * Assertions
      keepsNativeScriptBytes
    , keepsNativeScriptBytesIn
    , nativeScriptHash
    , keepsMetadataBytes

      -- * Fixtures
    , nonCanonicalNativeScript
    , nonCanonicalMultiSig
    , shelleyMaAuxData
    , alonzoAuxData
    , metadataMap
    , outputWithReferenceScript
    , keyHash
    ) where

import Kupo.Prelude

import Kupo.Data.Cardano
    ( Metadata
    , Script
    , ScriptHash
    , hasMetadataTag
    , hashMetadata
    , hashScript
    , metadataToText
    , scriptFromBytes
    , scriptToBytes
    , unsafeMetadataHashFromBytes
    , unsafeScriptHashFromBytes
    )
import Test.Hspec
    ( Expectation
    , shouldBe
    , shouldSatisfy
    )

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import qualified Kupo.Data.Database as DB

keepsNativeScriptBytes
    :: HasCallStack
    => ByteString
    -> Script
    -> Expectation
keepsNativeScriptBytes bytes script = do
    let taggedBytes = BS.cons 0 bytes
    scriptToBytes script `shouldBe` taggedBytes
    DB.script (DB.scriptToRow (hashScript script) script) `shouldBe` taggedBytes
    hashScript script `shouldBe` nativeScriptHash bytes
    scriptFromBytes taggedBytes `shouldBe` Just script

keepsNativeScriptBytesIn
    :: HasCallStack
    => ByteString
    -> Map ScriptHash Script
    -> Expectation
keepsNativeScriptBytesIn bytes scripts = do
    Map.keys scripts `shouldBe` [nativeScriptHash bytes]
    traverse_ (keepsNativeScriptBytes bytes) scripts

-- | The on-chain hash: blake2b-224 of the native script tag and the script bytes.
nativeScriptHash :: ByteString -> ScriptHash
nativeScriptHash =
    unsafeScriptHashFromBytes . digest (Proxy @Blake2b_224) . BS.cons 0

-- | Kupo keeps the bytes and the label, and its hash is the auxiliary data hash.
keepsMetadataBytes
    :: HasCallStack
    => ByteString
    -> Metadata
    -> Expectation
keepsMetadataBytes bytes metadata = do
    let auxDataHash = unsafeMetadataHashFromBytes $ digest (Proxy @Blake2b_256) bytes
    metadataToText metadata `shouldBe` encodeBase16 bytes
    hashMetadata metadata `shouldBe` auxDataHash
    metadata `shouldSatisfy` hasMetadataTag 1

-- | An all-of a signature and a time start, with indefinite-length arrays.
nonCanonicalNativeScript :: ByteString
nonCanonicalNativeScript =
    unsafeDecodeBase16 $ "9f01" <> "9f" <> "8200581c" <> keyHash <> "8204182a" <> "ff" <> "ff"

-- | An all-of a signature, with indefinite-length arrays: a Shelley script, which has no time
-- clauses.
nonCanonicalMultiSig :: ByteString
nonCanonicalMultiSig =
    unsafeDecodeBase16 $ "9f01" <> "9f" <> "8200581c" <> keyHash <> "ff" <> "ff"

-- | Shelley-MA auxiliary data: an array of 'metadataMap' and 'nonCanonicalNativeScript'.
shelleyMaAuxData :: ByteString
shelleyMaAuxData =
    unsafeDecodeBase16 ("82" <> metadataMap <> "81") <> nonCanonicalNativeScript

-- | Alonzo auxiliary data: tag 259 over 'metadataMap' and 'nonCanonicalNativeScript'.
alonzoAuxData :: ByteString
alonzoAuxData =
    unsafeDecodeBase16 ("d90103a200" <> metadataMap <> "0181") <> nonCanonicalNativeScript

-- | Metadata {1: "abc"}, with the label in a non-minimal encoding.
metadataMap :: Text
metadataMap =
    "a1180163616263"

-- | A Babbage output to an enterprise address with 1 ada and 'nonCanonicalNativeScript' as
-- reference script.
outputWithReferenceScript :: ByteString
outputWithReferenceScript =
    fields <> BS.pack [0x58, fromIntegral $ BS.length taggedScript] <> taggedScript
  where
    fields = unsafeDecodeBase16 $ "a300581d61" <> keyHash <> "011a000f424003d818"
    taggedScript = unsafeDecodeBase16 "8200" <> nonCanonicalNativeScript

keyHash :: Text
keyHash =
    "00112233445566778899aabbccddeeff00112233445566778899aabb"
