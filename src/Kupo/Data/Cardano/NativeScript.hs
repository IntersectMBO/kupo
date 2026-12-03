{-# LANGUAGE PatternSynonyms #-}

module Kupo.Data.Cardano.NativeScript
    ( NativeScript
    , pattern Ledger.Shelley.RequireSignature
    , pattern Ledger.Shelley.RequireAllOf
    , pattern Ledger.Shelley.RequireAnyOf
    , pattern Ledger.Shelley.RequireMOf
    , pattern Ledger.Allegra.RequireTimeExpire
    , pattern Ledger.Allegra.RequireTimeStart
    , pattern Ledger.Dijkstra.RequireGuard
    , KeyHash(..)
    , upgradeNativeScript
    , upgradeMultiSig
    ) where

import Kupo.Prelude

import Cardano.Ledger.Keys
    ( KeyHash (..)
    )
import Cardano.Ledger.MemoBytes
    ( MemoBytes (Memo)
    )

import qualified Cardano.Ledger.Allegra.Scripts as Ledger.Allegra
import qualified Cardano.Ledger.Dijkstra.Scripts as Ledger.Dijkstra
import qualified Cardano.Ledger.Shelley.Scripts as Ledger.Shelley

type NativeScript = Ledger.Dijkstra.DijkstraNativeScript DijkstraEra

-- | Upgrade a Conway native script and keep its on-chain bytes, which the ledger's
-- 'Ledger.Dijkstra.upgradeTimelock' re-encodes. A copy of the ledger's 'upgradeNativeScript'
-- (cardano-ledger#6296); the canary test in CardanoSpec says when to delete it.
upgradeNativeScript
    :: Ledger.Allegra.Timelock ConwayEra
    -- ^ A Conway native script with the bytes it was decoded from.
    -> NativeScript
upgradeNativeScript (Ledger.Allegra.MkTimelock (Memo raw bytes)) =
    case raw of
        Ledger.Allegra.TimelockSignature keyHash ->
            rewrap $ Ledger.Dijkstra.DijkstraRequireSignature keyHash
        Ledger.Allegra.TimelockAllOf scripts ->
            rewrap . Ledger.Dijkstra.DijkstraRequireAllOf $ upgradeNativeScript <$> scripts
        Ledger.Allegra.TimelockAnyOf scripts ->
            rewrap . Ledger.Dijkstra.DijkstraRequireAnyOf $ upgradeNativeScript <$> scripts
        Ledger.Allegra.TimelockMOf n scripts ->
            rewrap . Ledger.Dijkstra.DijkstraRequireMOf n $ upgradeNativeScript <$> scripts
        Ledger.Allegra.TimelockTimeStart slot ->
            rewrap $ Ledger.Dijkstra.DijkstraTimeStart slot
        Ledger.Allegra.TimelockTimeExpire slot ->
            rewrap $ Ledger.Dijkstra.DijkstraTimeExpire slot
  where
    rewrap = Ledger.Dijkstra.MkDijkstraNativeScript . (`Memo` bytes)

-- | Upgrade a Shelley script and keep its on-chain bytes, which later eras decode as the same
-- native script, with the same hash. The ledger's 'Ledger.Allegra.upgradeMultiSig' re-encodes.
upgradeMultiSig
    :: Ledger.Shelley.MultiSig ShelleyEra
    -- ^ A Shelley script with the bytes it was decoded from.
    -> NativeScript
upgradeMultiSig (Ledger.Shelley.MkMultiSig (Memo raw bytes)) =
    case raw of
        Ledger.Shelley.MultiSigSignature keyHash ->
            rewrap $ Ledger.Dijkstra.DijkstraRequireSignature keyHash
        Ledger.Shelley.MultiSigAllOf scripts ->
            rewrap . Ledger.Dijkstra.DijkstraRequireAllOf $ upgradeMultiSig <$> scripts
        Ledger.Shelley.MultiSigAnyOf scripts ->
            rewrap . Ledger.Dijkstra.DijkstraRequireAnyOf $ upgradeMultiSig <$> scripts
        Ledger.Shelley.MultiSigMOf n scripts ->
            rewrap . Ledger.Dijkstra.DijkstraRequireMOf n $ upgradeMultiSig <$> scripts
  where
    rewrap = Ledger.Dijkstra.MkDijkstraNativeScript . (`Memo` bytes)
