{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Cardano.Wallet.DijkstraDelegationSpec (spec) where

import Cardano.Address.Script (Script (RequireAllOf))
import Cardano.Pool.Types (PoolId (..))
import Cardano.Wallet.Address.Derivation.Shelley (ShelleyKey)
import Cardano.Wallet.Address.Discovery.Sequential (SeqState)
import Cardano.Wallet.DB.Arbitrary (InitialCheckpoint (..))
import Cardano.Wallet.DB.Store.Delegations.Layer
    ( CurrentEpochSlotting (..)
    )
import Cardano.Wallet.DB.Store.Info.Store (WalletInfo (..))
import Cardano.Wallet.DB.WalletState (fromGenesis)
import Cardano.Wallet.Delegation (VoteRequest (..))
import Cardano.Wallet.DummyTarget.Primitive.Types
    ( dummyGenesisParameters
    )
import Cardano.Wallet.Primitive.Ledger.Convert
    ( toLedgerCoin
    , toLedgerDelegatee
    )
import Cardano.Wallet.Primitive.NetworkId (NetworkDiscriminant (..))
import Cardano.Wallet.Primitive.Types
    ( EpochNo (..)
    , PoolLifeCycleStatus (..)
    , SlotNo (..)
    , WalletDelegation (..)
    , WalletDelegationStatus (..)
    )
import Cardano.Wallet.Primitive.Types.Coin (Coin (..))
import Cardano.Wallet.Primitive.Types.DRep (DRep (..))
import Cardano.Wallet.Transaction
    ( DelegationAction (..)
    , ErrCannotJoin (..)
    , VotingAction (..)
    )
import Control.Exception (evaluate)
import Data.Either (isLeft)
import Data.Maybe (fromJust, listToMaybe)
import Test.Hspec
    ( Spec
    , describe
    , errorCall
    , expectationFailure
    , it
    , shouldBe
    , shouldSatisfy
    , shouldThrow
    )
import Test.QuickCheck (property, (===))
import Prelude

import qualified Cardano.Balance.Tx.Eras as Write
import qualified Cardano.Ledger.Api as Cert
import qualified Cardano.Wallet.Delegation as WD
import qualified Cardano.Wallet.Shelley.Transaction.Unsigned as Unsigned
import qualified Data.ByteString as BS
import qualified Data.Set as Set

spec :: Spec
spec = do
    let pidA = PoolId (BS.replicate 28 1)
        knownPools = Set.singleton pidA
    describe "Dijkstra" $ do
        let era = Write.RecentEraDijkstra
            activePool = WalletDelegation (Delegating pidA) []
            unregistered = WalletDelegation NotDelegating []
            deposit = Coin 2_000_000
            credential = Right (RequireAllOf [])
            delegate = Unsigned.certificateFromDelegationActionLedger era credential
            vote = Unsigned.certificateFromVotingActionLedger era credential
            pool = PoolId (BS.replicate 28 1)
        it "allows changing the vote but rejects duplicate delegation" $ do
            let check = WD.guardJoin era knownPools activePool pidA Nothing
            check NotVotedYet `shouldBe` Right ()
            check VotedDifferently `shouldBe` Right ()
            check VotedSameAsBefore
                `shouldBe` Left (ErrAlreadyDelegatingVoting pidA)
            check NotVotedThisTime `shouldBe` Left (ErrAlreadyDelegating pidA)
        it "joins an unregistered wallet with an abstain vote"
            $ property
            $ \( InitialCheckpoint cp
                    :: InitialCheckpoint (SeqState 'Mainnet ShelleyKey)
                )
               wid
               meta ->
                    let info = WalletInfo wid meta dummyGenesisParameters
                        state = fromJust (fromGenesis cp info)
                        epoch = CurrentEpochSlotting (EpochNo 0) (SlotNo 0) Nothing
                    in  either
                            (const Nothing)
                            Just
                            ( WD.joinStakePoolDelegationAction
                                era
                                state
                                epoch
                                knownPools
                                pidA
                                PoolNotRegistered
                                NotVotedYet
                            )
                            === Just (JoinRegisteringKey pidA, Just (VoteRegisteringKey Abstain))
        it "registers a voting key only when needed" $ do
            WD.joinDRepVotingAction era Abstain unregistered False
                `shouldBe` Right (VoteRegisteringKey Abstain)
            WD.joinDRepVotingAction era Abstain unregistered True
                `shouldBe` Right (Vote Abstain)
        it
            "rejects deposit-free Conway registration and deregistration on upgrade"
            $ do
                let (cred, _) =
                        fromJust
                            $ Cert.getRegDepositTxCert
                                =<< listToMaybe (delegate (Just deposit) (JoinRegisteringKey pool))
                Cert.upgradeTxCert @Write.Dijkstra (Cert.RegTxCert cred)
                    `shouldSatisfy` isLeft
                Cert.upgradeTxCert @Write.Dijkstra (Cert.UnRegTxCert cred)
                    `shouldSatisfy` isLeft
        it "identifies the era when a required deposit is absent" $ do
            evaluate (delegate Nothing (JoinRegisteringKey pool))
                `shouldThrow` errorCall "RecentEraDijkstra: deposit required for stake registration"
            evaluate (delegate Nothing Quit)
                `shouldThrow` errorCall
                    "RecentEraDijkstra: deposit required for stake deregistration"
            evaluate (vote Nothing (VoteRegisteringKey Abstain))
                `shouldThrow` errorCall "RecentEraDijkstra: deposit required for vote registration"
        it "registers and refunds the exact stake deposit" $ do
            case delegate (Just deposit) (JoinRegisteringKey pool) of
                [registration, delegation] -> do
                    let (cred, amount) = fromJust (Cert.getRegDepositTxCert registration)
                    amount `shouldBe` toLedgerCoin deposit
                    Cert.getDelegTxCert delegation
                        `shouldBe` Just (cred, toLedgerDelegatee (Just pool) Nothing)
                    delegate Nothing (Join pool) `shouldBe` [delegation]
                    map Cert.getUnRegDepositTxCert (delegate (Just deposit) Quit)
                        `shouldBe` [Just (cred, amount)]
                _ -> expectationFailure "expected registration followed by delegation"
        it "registers with a deposit before delegating the vote" $ do
            case vote (Just deposit) (VoteRegisteringKey Abstain) of
                [registration, delegation] -> do
                    let (cred, amount) = fromJust (Cert.getRegDepositTxCert registration)
                    amount `shouldBe` toLedgerCoin deposit
                    Cert.getDelegTxCert delegation
                        `shouldBe` Just (cred, toLedgerDelegatee Nothing (Just Abstain))
                    vote Nothing (Vote Abstain) `shouldBe` [delegation]
                _ -> expectationFailure "expected registration followed by voting"
