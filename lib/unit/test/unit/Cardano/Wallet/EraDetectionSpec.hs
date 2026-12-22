{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Wallet.EraDetectionSpec (spec) where

import Cardano.Wallet.Primitive.Types.Tx.SealedTx
    ( SealedTx (..)
    , persistSealedTx
    , sealedTxFromBytes
    , sealedTxFromBytes'
    , sealedTxFromLedgerTx
    , unPersistSealedTx
    )
import Cardano.Wallet.Read.Tx.Gen (mkTxEra)
import Cardano.Wallet.Read.Tx.Gen.TxParameters
    ( Address (ShelleyAddress)
    , Lovelace (..)
    , TxParameters (txOutputs)
    , exampleTxParameters
    )
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)
import Prelude

import qualified Cardano.Wallet.Read as R
import qualified Data.ByteString as BS

-- An untagged envelope may be valid in multiple eras. Pin both the
-- bounded interpretation and the newest byte-preserving interpretation.
spec :: Spec
spec = describe "Untagged transaction CBOR" $ do
    check R.Shelley "Dijkstra"
    check R.Allegra "Dijkstra"
    check R.Mary "Dijkstra"
    check R.Alonzo "Conway"
    check R.Babbage "Conway"
    check R.Conway "Conway"
    check R.Dijkstra "Dijkstra"
    it "rejects malformed or trailing data" $ do
        sealedTxFromBytes "bad" `shouldSatisfy` isLeft
        sealedTxFromBytes (sample R.Conway <> "bad") `shouldSatisfy` isLeft
    it "returns a decoding error before Shelley"
        $ sealedTxFromBytes' (R.EraValue R.Byron) (sample R.Mary)
        `shouldSatisfy` isLeft
  where
    check :: R.IsEra era => R.Era era -> String -> Spec
    check era expected = it (show era) $ do
        let bytes = sample era
        fmap inspect (sealedTxFromBytes' (R.EraValue era) bytes)
            `shouldBe` Right (show era, bytes)
        fmap inspect (sealedTxFromBytes bytes)
            `shouldBe` Right (expected, bytes)
        fmap inspectPersisted (unPersistSealedTx bytes)
            `shouldBe` Right (expected, bytes)
    inspectPersisted t = (fst (inspect t), persistSealedTx t)
    inspect t = case unsafeReadTx t of
        R.EraValue (tx :: R.Tx e) -> (show (R.theEra @e), serialisedTx (sealedTxFromLedgerTx tx))

sample :: forall era. R.IsEra era => R.Era era -> BS.ByteString
sample _ =
    serialisedTx
        $ sealedTxFromLedgerTx
        $ mkTxEra @era
            exampleTxParameters
                { txOutputs =
                    (ShelleyAddress (BS.cons 96 (BS.replicate 28 1)), Lovelace 10000000)
                        :| []
                }
