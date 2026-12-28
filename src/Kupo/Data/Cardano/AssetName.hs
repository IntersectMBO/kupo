module Kupo.Data.Cardano.AssetName where

import Kupo.Prelude

import Cardano.Base.Bytes
    ( byteArrayFromByteString
    )
import Ouroboros.Consensus.Util
    ( eitherToMaybe
    )

import qualified Cardano.Ledger.Mary.Value as Ledger
import qualified Data.ByteString as BS

type AssetName = Ledger.AssetName

assetNameMaxLength :: Int
assetNameMaxLength = 32
{-# INLINABLE assetNameMaxLength #-}

unsafeAssetNameFromBytes :: HasCallStack => ByteString -> Ledger.AssetName
unsafeAssetNameFromBytes bytes =
    fromMaybe
        (error $ "tried to construct an asset name that is too long, from: " <> encodeBase16 bytes)
        (Ledger.mkAssetName $ byteArrayFromByteString bytes)
{-# INLINABLE unsafeAssetNameFromBytes #-}

assetNameFromText :: Text -> Maybe AssetName
assetNameFromText (encodeUtf8 -> bytes) = do
    -- NOTE: assuming base16 encoding, hence '2 *'
    guard (BS.length bytes <= 2 * assetNameMaxLength)
    unsafeAssetNameFromBytes <$> eitherToMaybe (decodeBase16 bytes)

assetNameToText :: AssetName -> Text
assetNameToText =
    encodeBase16 . Ledger.assetNameToByteString
{-# INLINABLE assetNameToText #-}
