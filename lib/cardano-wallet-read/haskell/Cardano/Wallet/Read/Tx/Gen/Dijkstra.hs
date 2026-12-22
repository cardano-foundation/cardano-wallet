{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}

module Cardano.Wallet.Read.Tx.Gen.Dijkstra
    ( mkDijkstraTx
    )
where

import Cardano.Ledger.Api
    ( DijkstraEra
    )
import Cardano.Wallet.Read.Tx.Gen.Address
    ( decodeShelleyAddress
    )
import Cardano.Wallet.Read.Tx.Gen.Mary
    ( mkMaryValue
    )
import Cardano.Wallet.Read.Tx.Gen.Shelley
    ( txins
    )
import Cardano.Wallet.Read.Tx.Gen.TxParameters
    ( Lovelace (..)
    , TxParameters (..)
    )
import Control.Lens
    ( (&)
    , (.~)
    )
import Data.Foldable
    ( toList
    )
import Data.Sequence.Strict
    ( fromList
    )
import Prelude

import Cardano.Ledger.Core qualified as L

-- | Start with ledger defaults for the top-level transaction. In particular
-- there are no sub-transactions, guard credentials or direct deposits.
mkDijkstraTx :: TxParameters -> L.Tx L.TopTx DijkstraEra
mkDijkstraTx TxParameters{txInputs, txOutputs} =
    L.mkBasicTx
        $ L.mkBasicTxBody
        & L.inputsTxBodyL .~ txins txInputs
        & L.outputsTxBodyL .~ fromList (map output (toList txOutputs))
  where
    output (address, Lovelace amount) =
        L.mkBasicTxOut (decodeShelleyAddress address) (mkMaryValue amount)
