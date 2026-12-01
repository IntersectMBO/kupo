module Kupo.Data.Cardano.Metadata
    ( Metadatum(..)
    , module Kupo.Data.Cardano.Metadata
    ) where

import Kupo.Prelude

import Data.Array.Byte
    ( ByteArray
    )

import Cardano.Ledger.Allegra.TxAuxData
    ( AllegraTxAuxData (..)
    )
import Cardano.Ledger.Alonzo.TxAuxData
    ( AlonzoTxAuxData (..)
    , AlonzoTxAuxDataRaw (..)
    )
import Cardano.Ledger.MemoBytes
    ( MemoBytes (Memo)
    , Memoized
    , getMemoRawBytes
    )
import Cardano.Ledger.Shelley.TxAuxData
    ( Metadatum (..)
    , ShelleyTxAuxData (..)
    )
import Data.Aeson
    ( (.:)
    )
import Kupo.Data.Cardano.MetadataHash
    ( MetadataHash
    , metadataHashToJson
    )
import Kupo.Data.Cardano.NativeScript
    ( upgradeNativeScript
    )
import Kupo.Data.Cardano.TransactionId
    ( TransactionId
    , transactionIdToJson
    )
import Ouroboros.Consensus.Util
    ( eitherToMaybe
    )

import qualified Cardano.Ledger.Allegra.Scripts as Ledger.Allegra
import qualified Cardano.Ledger.Core as Ledger
import qualified Cardano.Ledger.Shelley.TxAuxData as Ledger
import qualified Data.Aeson as Json
import qualified Data.Aeson.Encoding as Json
import qualified Data.Aeson.Key as Json.Key
import qualified Data.Aeson.KeyMap as Json.KeyMap
import qualified Data.Aeson.Types as Json
import qualified Data.ByteString.Short.Internal as SBS
import qualified Data.Map as Map
import qualified Data.Text as T
import qualified Data.Text.Read as T

type Metadata =
    AlonzoTxAuxData DijkstraEra

emptyMetadata :: Metadata
emptyMetadata =
    AlonzoTxAuxData mempty mempty mempty
{-# INLINABLE emptyMetadata #-}

mkMetadata :: Map Word64 Metadatum -> Metadata
mkMetadata labels =
    AlonzoTxAuxData labels mempty mempty
{-# INLINABLE mkMetadata #-}

hashMetadata :: Metadata -> MetadataHash
hashMetadata = Ledger.unTxAuxDataHash . Ledger.hashTxAuxData
{-# INLINABLE hashMetadata #-}

hasMetadataTag :: Word64 -> Metadata -> Bool
hasMetadataTag tag (AlonzoTxAuxData labels _ _) =
    tag `Map.member` labels

metadataToText :: Metadata -> Text
metadataToText =
    encodeBase16 . Ledger.originalBytes
{-# INLINABLE metadataToText #-}

metadataFromText :: Text -> Maybe Metadata
metadataFromText txt = do
    bytes <- eitherToMaybe $ decodeBase16 (encodeUtf8 txt)
    eitherToMaybe $ decodeCborAnn @DijkstraEra "Metadata" decCBOR (toLazy bytes)

metadataToJson :: Metadata -> Json.Encoding
metadataToJson (AlonzoTxAuxData labels _ _) =
    encodeMap show encodeMetadatum labels
  where
    encodeMetadatum :: Ledger.Metadatum -> Json.Encoding
    encodeMetadatum = \case
        Ledger.I n ->
            encodeObject [("int", Json.integer n)]
        Ledger.S txt ->
            encodeObject [("string", Json.text txt)]
        Ledger.B bytes ->
            encodeObject [("bytes", Json.text $ encodeBase16 (byteArrayToByteString bytes))]
        Ledger.List xs ->
            encodeObject [("list", Json.list encodeMetadatum xs)]
        Ledger.Map xs ->
            encodeObject [("map", Json.list encodeKeyPair xs)]

    encodeKeyPair :: (Ledger.Metadatum, Ledger.Metadatum) -> Json.Encoding
    encodeKeyPair (k, v) =
        encodeObject
            [ ( "k", encodeMetadatum k )
            , ( "v", encodeMetadatum v )
            ]

metadataFromJson :: Json.Value -> Json.Parser Metadata
metadataFromJson = fmap mkMetadata . Json.withObject "Metadata"
    (Json.KeyMap.foldrWithKey
        (\k v accum -> Map.insert
            <$> metadatumLabelFromJson k
            <*> metadatumFromJson v
            <*> accum
        )
        (pure Map.empty)
    )
  where
    metadatumLabelFromJson :: Json.Key -> Json.Parser Word64
    metadatumLabelFromJson key = do
        (lbl, remLbl) <- either fail pure (T.decimal $ Json.Key.toText key)
        guard (T.null remLbl)
        pure lbl

    metadatumFromJson :: Json.Value -> Json.Parser Metadatum
    metadatumFromJson = Json.withObject "Metadatum" $ \o -> asum
        [ metadatumIntFromJson o
        , metadatumStringFromJson o
        , metadatumBytesFromJson o
        , metadatumListFromJson o
        , metadatumMapFromJson o
        ]
      where
        metadatumIntFromJson :: Json.Object -> Json.Parser Metadatum
        metadatumIntFromJson o = do
            i <- o .: "int"
            pure (Ledger.I i)

        metadatumStringFromJson :: Json.Object -> Json.Parser Metadatum
        metadatumStringFromJson o = do
            s <- o .: "string"
            pure (Ledger.S s)

        metadatumBytesFromJson :: Json.Object -> Json.Parser Metadatum
        metadatumBytesFromJson o = do
            b <- (o .: "bytes")
              >>= either (fail . toString) pure . decodeBase16 . encodeUtf8 @Text
            pure (Ledger.B (byteStringToByteArray b))

        metadatumListFromJson :: Json.Object -> Json.Parser Metadatum
        metadatumListFromJson o = do
            xs <- (o .: "list") >>= traverse metadatumFromJson
            pure (Ledger.List xs)

        metadatumMapFromJson :: Json.Object -> Json.Parser Metadatum
        metadatumMapFromJson o = do
            xs <- (o .: "map") >>= traverse
                (Json.withObject "map" $ \m -> do
                    k <- m .: "k"
                    v <- m .: "v"
                    (,) <$> metadatumFromJson k <*> metadatumFromJson v
                )
            pure (Ledger.Map xs)

-- | The metadata of a transaction, with the id of that transaction and, for a
-- sub-transaction, the id of its top-level transaction.
metadataToJson' :: (TransactionId, Maybe TransactionId, MetadataHash, Metadata) -> Json.Encoding
metadataToJson' (transactionId, topLevelTransactionId, hash, meta) =
    encodeObject
        [ ("transaction_id", transactionIdToJson transactionId)
        , ("top_level_transaction_id", maybe Json.null_ transactionIdToJson topLevelTransactionId)
        , ("hash", metadataHashToJson hash)
        , ("raw", Json.text (metadataToText meta))
        , ("schema", metadataToJson meta)
        ]

fromShelleyMetadata :: ShelleyTxAuxData ShelleyEra -> Metadata
fromShelleyMetadata auxData@(ShelleyTxAuxData labels) =
    withOriginalBytes auxData $ AlonzoTxAuxDataRaw labels mempty mempty
{-# INLINABLE fromShelleyMetadata #-}

fromAllegraMetadata :: AllegraTxAuxData AllegraEra -> Metadata
fromAllegraMetadata auxData@(AllegraTxAuxData labels timelocks) =
    withOriginalBytes auxData $
        AlonzoTxAuxDataRaw labels (upgradeNativeScript . Ledger.Allegra.translateTimelock <$> timelocks) mempty
{-# INLINABLE fromAllegraMetadata #-}

fromMaryMetadata :: AllegraTxAuxData MaryEra -> Metadata
fromMaryMetadata auxData@(AllegraTxAuxData labels timelocks) =
    withOriginalBytes auxData $
        AlonzoTxAuxDataRaw labels (upgradeNativeScript . Ledger.Allegra.translateTimelock <$> timelocks) mempty
{-# INLINABLE fromMaryMetadata #-}

fromAlonzoMetadata :: AlonzoTxAuxData AlonzoEra -> Metadata
fromAlonzoMetadata auxData@(AlonzoTxAuxData labels timelocks plutus) =
    withOriginalBytes auxData $
        AlonzoTxAuxDataRaw labels (upgradeNativeScript . Ledger.Allegra.translateTimelock <$> timelocks) plutus
{-# INLINABLE fromAlonzoMetadata #-}

fromBabbageMetadata :: AlonzoTxAuxData BabbageEra -> Metadata
fromBabbageMetadata auxData@(AlonzoTxAuxData labels timelocks plutus) =
    withOriginalBytes auxData $
        AlonzoTxAuxDataRaw labels (upgradeNativeScript . Ledger.Allegra.translateTimelock <$> timelocks) plutus
{-# INLINABLE fromBabbageMetadata #-}

fromConwayMetadata :: AlonzoTxAuxData ConwayEra -> Metadata
fromConwayMetadata auxData@(AlonzoTxAuxData labels timelocks plutus) =
    withOriginalBytes auxData $
        AlonzoTxAuxDataRaw labels (upgradeNativeScript <$> timelocks) plutus
{-# INLINABLE fromConwayMetadata #-}

--
-- Helpers
--

-- | Dijkstra metadata with the bytes of the original era's auxiliary data, so that its
-- bytes and hash match the chain; the ledger's builder would encode it afresh.
withOriginalBytes
    :: Memoized auxData
    => auxData
    -- ^ Auxiliary data of an earlier era, as decoded from the chain.
    -> AlonzoTxAuxDataRaw DijkstraEra
    -- ^ Its contents, converted to Dijkstra.
    -> Metadata
withOriginalBytes auxData contents =
    MkAlonzoTxAuxData . Memo contents $ getMemoRawBytes auxData

-- | Converting between 'ByteArray' (unpinned) and 'ByteString' (pinned) copies the
-- bytes. Harmless: the ledger caps metadata byte strings at 64 bytes.
byteArrayToByteString :: ByteArray -> ByteString
byteArrayToByteString = fromShort . SBS.ShortByteString

byteStringToByteArray :: ByteString -> ByteArray
byteStringToByteArray = SBS.unShortByteString . toShort
