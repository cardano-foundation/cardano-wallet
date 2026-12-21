{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
-- Temporary: cardano-api 11.5 deprecates the legacy TxBody/TxBodyContent API
-- in favour of Cardano.Api.Experimental. Retiring these sites is cardano-api
-- removal work, owned by M1 -- specifically #5290, which deletes this shim
-- package outright. Remove this pragma when that lands.
{-# OPTIONS_GHC -Wno-deprecations #-}
{-# OPTIONS_GHC -Wno-orphans #-}
{-# OPTIONS_GHC -Wno-unused-imports #-}
{-# OPTIONS_GHC -Wno-unused-local-binds #-}
{-# OPTIONS_GHC -Wno-unused-matches #-}
{-# OPTIONS_GHC -Wno-unused-top-binds #-}

module Cardano.Api.Gen
    ( genAddressAny
    , genAddressAnyWithNetworkId
    , genAddressShelleyWithNetworkId
    , genAddressByronWithNetworkId
    , genAddressByron
    , genAddressInEra
    , genAddressShelley
    , genAlphaNum
    , genAssetIdNoAda
    , genAssetName
    , genByronKeyWitness
    , genCertIx
    , genCostModel
    , genCostModels
    , genEncodingBoundaryCoin
    , genEpochNo
    , genExecutionUnitPrices
    , genExecutionUnits
    , genExtraKeyWitnesses
    , genCoin
    , genMIRPot
    , genMIRTarget
    , genNat
    , genNetworkId
    , genNetworkMagic
    , genPaymentCredential
    , genPlutusLanguage
    , genPlutusScript
    , genPolicyId
    , genPoolId
    , genProtocolParametersUpdate
    , genPtr
    , genRational
    , genRationalInt64
    , genScript
    , genScriptData
    , genHashableScriptData
    , shrinkScriptData
    , genScriptHash
    , genScriptInAnyLang
    , genScriptInEra
    , genScriptValidity
    , genScriptWitnessStake
    , genSeed
    , genShelleyHash
    , genShelleyWitnessSigningKey
    , genSignedQuantity
    , genSignedValue
    , genSigningKey
    , genSimpleScript
    , genSlotNo
    , genSlotNo32
    , genStakeAddress
    , genStakeAddressReference
    , genStakeCredential
    , genStakePoolMetadata
    , genStakePoolMetadataReference
    , genStakePoolParameters
    , genStakePoolRelay
    , genTtl
    , genTx
    , genTxAuxScripts
    , genTxBody
    , genTxBodyContent
    , genTxBodyForBalancing
    , genTxCertificate
    , genTxCertificates
    , genTxFee
    , genTxForBalancing
    , genTxId
    , genTxIn
    , genTxIndex
    , genTxInEra
    , genTxInsCollateral
    , genTxIx
    , genTxMetadata
    , genTxMetadataInEra
    , genTxMetadataValue
    , genTxMintValue
    , genTxOut
    , genTxOutDatum
    , genTxOutValue
    , genTxReturnCollateral
    , genTxScriptValidity
    , genTxTotalCollateral
    , genTxValidityLowerBound
    , genTxValidityRange
    , genTxValidityUpperBound
    , genTxWithdrawals
    , genUnsignedQuantity
    , genUpdateProposal
    , genValueForMinting
    , genValueForTxOut
    , genVerificationKey
    , genVerificationKeyHash
    , genWithdrawalInfo
    , genWitness
    , genWitnesses
    , genWitnessNetworkIdOrByronAddress
    , genWitnessStake
    , genValidProtocolVersion
    , withEraWitness
    ) where

import Cardano.Api
    ( Address
    , AddressAny (..)
    , AddressInEra
    , AlonzoOnwardsPParams (..)
    , AnyPlutusScriptVersion (..)
    , AnyScriptLanguage (AnyScriptLanguage)
    , AnyScriptWitness (..)
    , AsType (..)
    , AssetId (..)
    , AssetName (..)
    , BabbageEra
    , BuildTx
    , BuildTxWith (BuildTxWith)
    , ByronAddr
    , ByronEra
    , CardanoEra (..)
    , CommonProtocolParametersUpdate (..)
    , Convert (..)
    , ConwayEra
    , ConwayEraOnwards (..)
    , CostModel (..)
    , DeprecatedAfterBabbagePParams (..)
    , DeprecatedAfterMaryPParams (..)
    , Eon (..)
    , EpochNo (EpochNo)
    , EraBasedProtocolParametersUpdate (..)
    , ExecutionUnitPrices (..)
    , ExecutionUnits (ExecutionUnits)
    , Featured (..)
    , HasTypeProxy (AsType)
    , Hash (..)
    , HashableScriptData
    , InAnyCardanoEra (..)
    , IntroducedInBabbagePParams (..)
    , Key (..)
    , KeyWitness
    , KeyWitnessInCtx (KeyWitnessForSpending, KeyWitnessForStakeAddr)
    , LedgerProtocolParameters (..)
    , MaryEraOnwards (..)
    , NetworkId (..)
    , NetworkMagic (NetworkMagic)
    , PaymentCredential (..)
    , PlutusScript (..)
    , PlutusScriptOrReferenceInput (..)
    , PlutusScriptVersion
    , PolicyAssets (..)
    , PolicyId (PolicyId)
    , PraosNonce
    , Quantity
    , ReferenceScript (..)
    , Script (..)
    , ScriptData (..)
    , ScriptDatum (..)
    , ScriptHash
    , ScriptInAnyLang (..)
    , ScriptInEra (..)
    , ScriptLanguage (..)
    , ScriptLanguageInEra
    , ScriptValidity (..)
    , ScriptWitness (..)
    , ScriptWitnessInCtx
        ( ScriptWitnessForSpending
        , ScriptWitnessForStakeAddr
        )
    , SerialiseAsCBOR (deserialiseFromCBOR, serialiseToCBOR)
    , ShelleyAddr
    , ShelleyBasedEra (..)
    , ShelleyToAlonzoPParams (..)
    , ShelleyToBabbageEra (..)
    , ShelleyWitnessSigningKey (..)
    , SimpleScript (..)
    , SimpleScriptOrReferenceInput (..)
    , SlotNo (SlotNo)
    , StakeAddress
    , StakeAddressReference (NoStakeAddress, StakeAddressByValue)
    , StakeCredential (..)
    , ToJSON
    , Tx
    , TxAuxScripts (..)
    , TxBody
    , TxBodyContent (TxBodyContent, txInsCollateral)
    , TxBodyError
    , TxCertificates (..)
    , TxExtraKeyWitnesses (..)
    , TxFee (..)
    , TxId (..)
    , TxIn (..)
    , TxInsCollateral (..)
    , TxInsReference (TxInsReferenceNone)
    , TxIx (..)
    , TxMetadata (..)
    , TxMetadataInEra (..)
    , TxMetadataValue (..)
    , TxMintValue (..)
    , TxOut (..)
    , TxOutDatum (..)
    , TxOutValue (..)
    , TxProposalProcedures (..)
    , TxReturnCollateral (..)
    , TxScriptValidity (TxScriptValidity)
    , TxTotalCollateral (..)
    , TxUpdateProposal (..)
    , TxValidityLowerBound (TxValidityLowerBound)
    , TxValidityUpperBound (..)
    , TxVotingProcedures (..)
    , TxWithdrawals (..)
    , UpdateProposal (UpdateProposal)
    , Value
    , WitCtxMint
    , WitCtxStake
    , WitCtxTxIn
    , Witness (..)
    , byronAddressInEra
    , collectTxBodyScriptWitnesses
    , conwayEraOnwardsConstraints
    , createTransactionBody
    , deserialiseFromRawBytesHex
    , forEraMaybeEon
    , hashScript
    , languageOfScriptLanguageInEra
    , makeByronAddress
    , makePraosNonce
    , makeShelleyAddress
    , makeShelleyBootstrapWitness
    , makeShelleyKeyWitness
    , makeSignedTransaction
    , makeStakeAddress
    , mkTxProposalProcedures
    , mkTxVotingProcedures
    , scriptLanguageSupportedInEra
    , shelleyAddressInEra
    , shelleyToBabbageEraConstraints
    , toAlonzoCostModels
    , toAlonzoExUnits
    , toAlonzoPrices
    , toLedgerNonce
    )
import Cardano.Api.Byron
    ( KeyWitness (ByronKeyWitness)
    , WitnessNetworkIdOrByronAddress (..)
    )
import Cardano.Ledger.Api
    ( emptyPParams
    )
import Cardano.Ledger.Credential.Safe
    ( Ptr
    , SlotNo32 (..)
    , safePtr
    )
import Cardano.Ledger.DRep
    ( DRep (..)
    )
import Cardano.Ledger.Hashes
    ( unsafeMakeSafeHash
    )
import Cardano.Ledger.Plutus.Language
    ( Language (..)
    )
import Data.Aeson
    ( ToJSON (..)
    , (.=)
    )
import Data.ByteString
    ( ByteString
    )
import Data.Coerce
    ( coerce
    )
import Data.IP
    ( fromHostAddress
    , fromHostAddress6
    )
import Data.Int
    ( Int64
    )
import Data.IntCast
    ( intCast
    )
import Data.List
    ( nub
    )
import Data.Map
    ( Map
    )
import Data.Maybe
    ( fromMaybe
    , isJust
    )
import Data.Maybe.Strict
    ( strictMaybeToMaybe
    )
import Data.Ratio
    ( Ratio
    , (%)
    )
import Data.Set
    ( Set
    )
import Data.String
    ( fromString
    )
import Data.Text
    ( Text
    )
import Data.Traversable
    ( for
    )
import Data.Word
    ( Word16
    , Word32
    , Word64
    )
import GHC.IsList
    ( fromList
    )
import Network.Socket
    ( PortNumber
    )
import Numeric.Natural
    ( Natural
    )
import Test.Cardano.Chain.UTxO.Gen
    ( genVKWitness
    )
import Test.Cardano.Crypto.Gen
    ( genProtocolMagicId
    )
import Test.Cardano.Ledger.Conway.Arbitrary
    (
    )
import Test.Cardano.Ledger.Core.Arbitrary
    (
    )
import Test.QuickCheck
    ( Gen
    , Large (..)
    , NonNegative (..)
    , Positive (..)
    , arbitrary
    , arbitraryASCIIChar
    , arbitraryBoundedIntegral
    , arbitrarySizedNatural
    , choose
    , chooseInt
    , chooseInteger
    , elements
    , frequency
    , infiniteListOf
    , liftArbitrary
    , liftShrink2
    , listOf
    , listOf1
    , oneof
    , scale
    , shrink
    , shrinkList
    , sized
    , vector
    , vectorOf
    )
import Test.QuickCheck.Hedgehog
    ( hedgehog
    )
import Test.QuickCheck.Instances.ByteString
    (
    )
import Prelude

import qualified Cardano.Api as Api
import qualified Cardano.Api.Compatible.Certificate as Compat
import qualified Cardano.Api.Experimental.Certificate as Exp
import qualified Cardano.Api.Ledger as Ledger
import qualified Cardano.Base.IP as Base
import qualified Cardano.Binary as CBOR
import qualified Cardano.Crypto.Hash as Crypto
import qualified Cardano.Crypto.Seed as Crypto
import qualified Cardano.Ledger.Alonzo.Scripts as Alonzo
import qualified Cardano.Ledger.Api as Ledger
import qualified Cardano.Ledger.BaseTypes as Ledger
import qualified Cardano.Ledger.Coin as Ledger
import qualified Cardano.Ledger.Shelley.API as Ledger
import qualified Cardano.Ledger.Shelley.TxBody as Ledger
import qualified Data.Aeson as Aeson
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Short as SBS
import qualified Data.Map as Map
import qualified Data.Map.Ordered.Strict as OMap
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified PlutusLedgerApi.Test.V1.EvaluationContext as V1
import qualified PlutusLedgerApi.Test.V2.EvaluationContext as V2
import qualified PlutusLedgerApi.Test.V3.EvaluationContext as V3

--------------------------------------------------------------------------------
-- Constants
--------------------------------------------------------------------------------

type Lovelace = Ledger.Coin

-- | The smallest quantity of lovelace that can appear in a transaction output's
--   value map.
--
-- In practice, the protocol parameters may require this value to be higher, so
-- this is an absolute minimum.
txOutMinLovelace :: Integer
txOutMinLovelace = 0

-- | The greatest quantity of lovelace that can appear in a transaction output's
--   value map.
--
-- In practice, this is limited by the total available supply of lovelace.
txOutMaxLovelace :: Integer
txOutMaxLovelace = 45_000_000_000_000_000

--------------------------------------------------------------------------------
-- Temporary
--------------------------------------------------------------------------------

withEraWitness :: (Eon eon) => CardanoEra era -> (eon era -> a) -> a
withEraWitness era f = case forEraMaybeEon era of
    Nothing -> error "unsupported era"
    Just se -> f se

--------------------------------------------------------------------------------
-- Generators
--------------------------------------------------------------------------------

genShelleyHash
    :: Gen (Crypto.Hash Crypto.Blake2b_256 Ledger.EraIndependentTxBody)
genShelleyHash = return . Crypto.castHash $ Crypto.hashWith CBOR.serialize' ()

genTxIn :: Gen TxIn
genTxIn = TxIn <$> genTxId <*> genTxIndex

genTxId :: Gen TxId
genTxId = TxId <$> genShelleyHash

genTxIndex :: Gen TxIx
genTxIndex =
    oneof
        [ (TxIx . intCast) <$> (arbitrary @Word16)
        , -- FIXME: cardano-api uses a full Word here, yet the ledger uses Word16
          -- and we'll fail to construct a tx unless we constrain ourselves to
          -- Word16 here.
          TxIx . fromIntegral . getNonNegative
            <$> (arbitrary @(NonNegative Int))
            -- For some bias towards small values
        ]

genTxInsCollateral :: CardanoEra era -> Gen (TxInsCollateral era)
genTxInsCollateral era = withEraWitness era $ \supported ->
    oneof
        [ pure TxInsCollateralNone
        , TxInsCollateral supported
            <$> scale (`div` 3) (listOf genTxIn)
        ]

genSlotNo :: Gen SlotNo
genSlotNo = do
    boundary <- genBoundary
    frequency
        [ (20, pure $ SlotNo boundary)
        , (20, pure $ SlotNo (maxBound @Word64 - boundary))
        , (60, SlotNo <$> arbitrary @Word64)
        ]
  where
    genBoundary = choose (0, maxBound @Word64 `div` 2)

genSlotNo32 :: Gen SlotNo32
genSlotNo32 = do
    offset <- genOffset
    frequency
        [ (20, pure $ SlotNo32 offset)
        , (20, pure $ SlotNo32 (maxBound @Word32 - offset))
        , (60, SlotNo32 <$> arbitrary @Word32)
        ]
  where
    genOffset = choose (0, 10_000)

genCoin :: Gen Ledger.Coin
genCoin =
    frequency
        [ (60, genCoinForTxOutAdaValue)
        , (40, fromIntegral @Integer <$> choose (1_000_000, 1_000_000_000))
        ]

genCoinForTxOutAdaValue :: Gen Ledger.Coin
genCoinForTxOutAdaValue =
    frequency
        [ (60, fromIntegral @Integer <$> choose (1_000_000, 1_000_000_000))
        , (10, fromIntegral <$> choose (txOutMinLovelace, txOutMaxLovelace))
        , (30, genEncodingBoundaryCoin)
        ]

genEncodingBoundaryCoin :: Gen Ledger.Coin
genEncodingBoundaryCoin = do
    -- https://json.nlohmann.me/features/binary_formats/cbor/
    -- Generate a point near a boundary
    -- However, the three first ones are below the minimum utxo value on
    -- mainnet, and are less useful to generate (in that context).
    boundary <-
        frequency
            [ (1, pure 24)
            , (1, pure 256) -- 2^ 8
            , (8, pure 65_536) -- 2^16
            , (90, pure 4_294_967_296) -- 2^32
            ]

    offset <-
        frequency
            [ (1, fromIntegral @Integer <$> choose (-10, 10))
            , -- Either offset by -1 (just below boundary), or 0 (just above boundary)
              (1, fromIntegral @Integer <$> choose (-1, 0))
            , -- Offset by values close to common fee values, in both the positive
              -- and negative direction, with the hope that this helps find
              -- corner-cases.
              (1, fromIntegral @Integer <$> choose (-220_000, -150_000))
            , (1, fromIntegral @Integer <$> choose (150_000, 220_000))
            , (1, fromIntegral @Integer <$> choose (-1_000_000, 1_000_000))
            ]
    pure $ max 0 $ boundary + offset

genTxFee :: CardanoEra era -> Gen (TxFee era)
genTxFee era = withEraWitness era $ \supported ->
    TxFeeExplicit supported <$> genCoin

genTtl :: Gen SlotNo
genTtl = genSlotNo

genTxValidityLowerBound
    :: CardanoEra era -> Gen (TxValidityLowerBound era)
genTxValidityLowerBound era = withEraWitness era $ \supported ->
    TxValidityLowerBound supported <$> genTtl

genTxValidityUpperBound
    :: CardanoEra era -> Gen (TxValidityUpperBound era)
genTxValidityUpperBound era = withEraWitness era $ \supported ->
    TxValidityUpperBound supported
        <$> oneof
            [ Just <$> genTtl
            , pure Nothing
            ]

genTxValidityRange
    :: CardanoEra era
    -> Gen (TxValidityLowerBound era, TxValidityUpperBound era)
genTxValidityRange era =
    (,)
        <$> genTxValidityLowerBound era
        <*> genTxValidityUpperBound era

genTxScriptValidity :: CardanoEra era -> Gen (TxScriptValidity era)
genTxScriptValidity era = withEraWitness era $ \supported ->
    TxScriptValidity supported <$> genScriptValidity

genScriptValidity :: Gen ScriptValidity
genScriptValidity = elements [ScriptInvalid, ScriptValid]

genSeed :: Int -> Gen Crypto.Seed
genSeed n = (Crypto.mkSeedFromBytes . BS.pack) <$> vector n

genSigningKey
    :: (Key keyrole) => AsType keyrole -> Gen (SigningKey keyrole)
genSigningKey roletoken = do
    seed <- genSeed (fromIntegral seedSize)
    let sk = deterministicSigningKey roletoken seed
    return sk
  where
    seedSize :: Word
    seedSize = deterministicSigningKeySeedSize roletoken

genVerificationKey
    :: (Key keyrole, HasTypeProxy keyrole)
    => AsType keyrole
    -> Gen (VerificationKey keyrole)
genVerificationKey roletoken = getVerificationKey <$> genSigningKey roletoken

genVerificationKeyHash
    :: (Key keyrole, HasTypeProxy keyrole)
    => AsType keyrole
    -> Gen (Hash keyrole)
genVerificationKeyHash roletoken =
    verificationKeyHash <$> genVerificationKey roletoken

genExtraKeyWitnesses
    :: CardanoEra era -> Gen (TxExtraKeyWitnesses era)
genExtraKeyWitnesses era =
    case forEraMaybeEon era of
        Nothing -> pure TxExtraKeyWitnessesNone
        Just supported ->
            oneof
                [ pure TxExtraKeyWitnessesNone
                , TxExtraKeyWitnesses supported
                    <$> scale (`div` 3) (listOf (genVerificationKeyHash AsPaymentKey))
                ]

genTxTotalCollateral :: CardanoEra era -> Gen (TxTotalCollateral era)
genTxTotalCollateral era = withEraWitness era $ \supported ->
    frequency
        [ (95, pure TxTotalCollateralNone)
        , (5, TxTotalCollateral supported <$> genCoin)
        ]

genTxReturnCollateral
    :: CardanoEra era -> Gen (TxReturnCollateral ctx era)
genTxReturnCollateral era = withEraWitness era $ \supported ->
    frequency
        [ (95, pure TxReturnCollateralNone)
        , (5, TxReturnCollateral supported <$> genTxOut era)
        ]

genPlutusScript :: PlutusScriptVersion lang -> Gen (PlutusScript lang)
genPlutusScript _ =
    -- Use a minimal valid "always succeeds" script instead of arbitrary bytes.
    -- The new cardano-api validates scripts during TxBody creation, so random
    -- bytes will fail with TxBodyPlutusScriptDecodeError.
    -- This hex-encoded script is: (\_ _ _ -> ()) in UPLC flat format.
    pure
        $ PlutusScriptSerialised
        $ SBS.pack
            [ 0x4d
            , 0x01
            , 0x00
            , 0x00
            , 0x33
            , 0x22
            , 0x22
            , 0x20
            , 0x05
            , 0x12
            , 0x00
            , 0x12
            , 0x00
            , 0x11
            ]

genPlutusScriptOrReferenceInput
    :: PlutusScriptVersion lang
    -> Gen (PlutusScriptOrReferenceInput lang)
genPlutusScriptOrReferenceInput lang =
    -- TODO add proper generator, perhaps as part of ADP-1655
    PScript <$> genPlutusScript lang

genSimpleScript :: Gen SimpleScript
genSimpleScript =
    sized genTerm
  where
    genTerm 0 = oneof nonRecursive
    genTerm n =
        frequency
            [ (3, oneof (recursive n))
            , (1, oneof nonRecursive)
            ]

    -- Non-recursive generators
    nonRecursive =
        [ RequireSignature . verificationKeyHash
            <$> genVerificationKey AsPaymentKey
        , RequireTimeBefore <$> genSlotNo
        , RequireTimeAfter <$> genSlotNo
        ]

    -- Recursive generators
    recursive n =
        [ RequireAllOf <$> scale (`mod` 10) (listOf $ recurse n)
        , RequireAnyOf <$> scale (`mod` 10) (listOf $ recurse n)
        , do
            ts <- scale (`mod` 10) $ listOf $ recurse n
            m <- choose (0, length ts)
            return (RequireMOf m ts)
        ]

    recurse n = do
        (Positive m) <- arbitrary
        genTerm (n `div` (m + 3))

genReferenceInput :: Gen TxIn
genReferenceInput = genTxIn

genSimpleScriptOrReferenceInput
    :: Gen (SimpleScriptOrReferenceInput lang)
genSimpleScriptOrReferenceInput =
    oneof
        [ SScript
            <$> genSimpleScript
        , SReferenceScript
            <$> genReferenceInput
        ]

genScript :: ScriptLanguage lang -> Gen (Script lang)
genScript = \case
    SimpleScriptLanguage -> SimpleScript <$> genSimpleScript
    PlutusScriptLanguage lang -> PlutusScript lang <$> genPlutusScript lang

genScriptInAnyLang :: Maybe (CardanoEra era) -> Gen ScriptInAnyLang
genScriptInAnyLang optionalEra =
    oneof
        [ ScriptInAnyLang lang <$> genScript lang
        | AnyScriptLanguage lang <- [minBound .. maxBound]
        , case optionalEra of
            Nothing -> True
            Just era -> withEraWitness era $ \supported ->
                isJust (scriptLanguageSupportedInEra supported lang)
        ]

genScriptInEra :: CardanoEra era -> Gen (ScriptInEra era)
genScriptInEra era = withEraWitness era $ \supported ->
    oneof
        [ ScriptInEra langInEra <$> genScript lang
        | AnyScriptLanguage lang <- [minBound .. maxBound]
        , Just langInEra <-
            [scriptLanguageSupportedInEra supported lang]
        ]

genScriptHash :: Gen ScriptHash
genScriptHash = do
    ScriptInAnyLang _ script <- genScriptInAnyLang Nothing
    return (hashScript script)

genAssetName :: Gen AssetName
genAssetName =
    frequency
        -- mostly from a small number of choices, so we get plenty of repetition
        [ (9, elements $ UnsafeAssetName <$> ["", "a", "b", "c"])
        ,
            ( 1
            , UnsafeAssetName . fromString <$> (scale (min 32) (listOf genAlphaNum))
            )
        , (1, UnsafeAssetName . fromString <$> (vectorOf 1 genAlphaNum))
        , (1, UnsafeAssetName . fromString <$> (vectorOf 32 genAlphaNum))
        ]

genAlphaNum :: Gen Char
genAlphaNum =
    elements
        "abcdefghiklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"

genPolicyId :: Gen PolicyId
genPolicyId =
    frequency
        -- Mostly from a small number of choices, so we get plenty of repetition.
        --
        -- And because of the additional choice of asset name we repeat ourselves
        -- even more here.
        [ (80, pure $ policyIdFromHex ('a' : replicate 55 '0'))
        ,
            ( 18
            , elements [policyIdFromHex (x : replicate 55 '0') | x <- ['a' .. 'c']]
            )
        , -- and some from the full range of the type
          (2, PolicyId <$> genScriptHash)
        ]
  where
    policyIdFromHex :: String -> PolicyId
    policyIdFromHex s =
        case deserialiseFromRawBytesHex (BS.pack (fromIntegral . fromEnum <$> s)) of
            Right pid -> pid
            Left e -> error $ "policyIdFromHex: " <> show e

genAssetIdNoAda :: Gen AssetId
genAssetIdNoAda = AssetId <$> genPolicyId <*> genAssetName

-- | Generate a positive or negative quantity.
genSignedQuantity :: Gen Quantity
genSignedQuantity = do
    (Large (n :: Int64)) <- arbitrary
    pure $ fromIntegral n

-- | Generate a 'Value' suitable for usage in a transaction output, i.e. any
-- asset ID and a positive quantity.
genValueForTxOut :: Gen Value
genValueForTxOut = do
    assetIds <-
        oneof
            [ nub <$> scale (`div` 4) (listOf genAssetIdNoAda)
            , pure []
            ]
    assetQuantities <- infiniteListOf genUnsignedQuantity
    ada <- fromIntegral <$> genCoinForTxOutAdaValue
    return $ fromList $ (AdaAssetId, ada) : zip assetIds assetQuantities

-- | Generate a 'Value' which could represent the balance of a partial
-- transaction, where both ada and other assets can be included, and quantities
-- can be both positive and negative.
genSignedValue :: Gen Value
genSignedValue = do
    assetIds <-
        oneof
            [ nub <$> scale (`div` 4) (listOf genAssetIdNoAda)
            , pure []
            ]
    assetQuantities <- infiniteListOf genSignedQuantity
    ada <-
        fromIntegral
            <$> oneof
                [ genCoin
                , negate <$> genCoin
                ]
    return $ fromList $ (AdaAssetId, ada) : zip assetIds assetQuantities

-- | Generate a 'Value' suitable for minting, i.e. non-ADA asset ID and a
-- positive or negative quantity.
genValueForMinting :: Gen [(AssetId, Quantity)]
genValueForMinting =
    listOf ((,) <$> genAssetIdNoAda <*> genSignedQuantity)

genTxMintValue
    :: forall era. CardanoEra era -> Gen (TxMintValue BuildTx era)
genTxMintValue era = withEraWitness era $ \supported ->
    do
        let
            scriptWitnessGenerators :: Gen (ScriptWitness WitCtxMint era)
            scriptWitnessGenerators =
                oneof
                    [ genScriptWitnessMint langInEra
                    | AnyScriptLanguage lang <- [minBound .. maxBound]
                    , Just langInEra <-
                        [ scriptLanguageSupportedInEra
                            (convert supported)
                            lang
                        ]
                    ]
            mints = do
                policy <- genPolicyId
                assets <-
                    PolicyAssets . Map.fromList
                        <$> listOf
                            ((,) <$> genAssetName <*> genSignedQuantity)
                script <- BuildTxWith <$> scriptWitnessGenerators
                pure (policy, (assets, script))

        oneof
            [ pure TxMintNone
            , scale (`div` 3)
                $ TxMintValue supported . Map.fromList
                    <$> listOf mints
            ]

genNetworkMagic :: Gen NetworkMagic
genNetworkMagic = do
    (Large n) <- arbitrary
    pure $ NetworkMagic n

genNetworkId :: Gen NetworkId
genNetworkId =
    frequency
        [ (95, pure Mainnet)
        , (5, Testnet <$> genNetworkMagic)
        ]

genStakeCredential :: Gen StakeCredential
genStakeCredential =
    oneof
        [ byKey
        , byScript
        ]
  where
    byKey = do
        vKey <- genVerificationKey AsStakeKey
        return . StakeCredentialByKey $ verificationKeyHash vKey

    byScript = StakeCredentialByScript <$> genScriptHash

genStakeAddress :: Gen StakeAddress
genStakeAddress = makeStakeAddress <$> genNetworkId <*> genStakeCredential

genHashableScriptData :: Gen HashableScriptData
genHashableScriptData = do
    sd <- genScriptData
    case deserialiseFromCBOR AsHashableScriptData $ serialiseToCBOR sd of
        Left e -> error $ "genHashableScriptData: " <> show e
        Right r -> return r

genScriptData :: Gen ScriptData
genScriptData =
    sized genTerm
  where
    genTerm 0 = oneof nonRecursive
    genTerm n =
        frequency
            [ (1, recursive n)
            , (3, oneof nonRecursive)
            ]

    -- Non-recursive generators
    nonRecursive =
        [ do
            (Large (n :: Int64)) <- arbitrary
            pure $ ScriptDataNumber $ fromIntegral n
        , do
            n <- choose (0, 64)
            (ScriptDataBytes . BS.pack) <$> vector n
        ]

    recursive n = do
        k <- choose (0, n)
        let smallerGen = genTerm (n `div` (max k 1))
        oneof
            [ ScriptDataList
                <$> vectorOf k smallerGen
            , ScriptDataMap
                <$> vectorOf k ((,) <$> smallerGen <*> smallerGen)
            , ScriptDataConstructor
                <$> genConstructorIx
                <*> vectorOf k smallerGen
            ]

    -- NOTE: Negative values would trigger "Impossible" errors to be
    -- thrown. This seems expected and fine:
    -- https://github.com/IntersectMBO/cardano-ledger/pull/2333#issuecomment-864159342
    genConstructorIx :: Gen Integer
    genConstructorIx =
        frequency
            [ (45, arbitrarySizedNatural)
            , (40, choose (0, 5))
            , (5, fromIntegral <$> arbitrary @Word64)
            ]

shrinkScriptData :: ScriptData -> [ScriptData]
shrinkScriptData s =
    aggressivelyShrink s ++ case s of
        ScriptDataList l ->
            ScriptDataList <$> shrinkList shrinkScriptData l
        ScriptDataMap m ->
            ScriptDataMap <$> shrinkList (shrinkTuple shrinkScriptData) m
        ScriptDataNumber n -> ScriptDataNumber <$> shrink n
        ScriptDataBytes bs -> ScriptDataBytes <$> shrink bs
        ScriptDataConstructor n l ->
            uncurry ScriptDataConstructor
                <$> liftShrink2 shrink (shrinkList shrinkScriptData) (n, l)
  where
    aggressivelyShrink = \case
        ScriptDataList l -> l
        ScriptDataMap m -> map snd m
        ScriptDataNumber _ -> []
        ScriptDataBytes _ -> []
        ScriptDataConstructor _ l -> l

    shrinkTuple :: (a -> [a]) -> (a, a) -> [(a, a)]
    shrinkTuple f = liftShrink2 f f

genExecutionUnits :: Gen ExecutionUnits
genExecutionUnits = do
    Large steps <- arbitrary
    Large mem <- arbitrary
    let fromWord64 = fromIntegral @Word64
    pure $ ExecutionUnits (fromWord64 steps) (fromWord64 mem)

genTxWithdrawals :: CardanoEra era -> Gen (TxWithdrawals BuildTx era)
genTxWithdrawals era = withEraWitness era $ \supported -> do
    frequency
        [ (1, pure TxWithdrawalsNone)
        , (1, pure $ TxWithdrawals supported [])
        ,
            ( 3
            , TxWithdrawals supported
                <$> scale (`div` 3) (listOf (genWithdrawalInfo era))
            )
        ]

genWithdrawalInfo
    :: CardanoEra era
    -> Gen
        ( StakeAddress
        , Lovelace
        , BuildTxWith BuildTx (Witness WitCtxStake era)
        )
genWithdrawalInfo era = do
    stakeAddr <- genStakeAddress
    amt <- genCoin
    wit <- BuildTxWith <$> genWitnessStake era
    pure (stakeAddr, amt, wit)

genWitnessStake :: CardanoEra era -> Gen (Witness WitCtxStake era)
genWitnessStake era = withEraWitness era $ \support ->
    oneof
        $ [pure $ KeyWitness KeyWitnessForStakeAddr]
            <> [ ScriptWitness ScriptWitnessForStakeAddr
                    <$> genScriptWitnessStake langInEra
               | AnyScriptLanguage lang <- [minBound .. maxBound]
               , Just langInEra <-
                    [scriptLanguageSupportedInEra support lang]
               ]

genWitnessSpend :: CardanoEra era -> Gen (Witness WitCtxTxIn era)
genWitnessSpend era = withEraWitness era $ \support ->
    oneof
        $ [pure $ KeyWitness KeyWitnessForSpending]
            <> [ ScriptWitness ScriptWitnessForSpending
                    <$> genScriptWitnessSpend langInEra
               | AnyScriptLanguage lang <- [minBound .. maxBound]
               , Just langInEra <-
                    [scriptLanguageSupportedInEra support lang]
               ]

genScriptWitnessMint
    :: ScriptLanguageInEra lang era
    -> Gen (ScriptWitness WitCtxMint era)
genScriptWitnessMint langEra =
    case languageOfScriptLanguageInEra langEra of
        SimpleScriptLanguage ->
            SimpleScriptWitness langEra <$> genSimpleScriptOrReferenceInput
        (PlutusScriptLanguage ver) ->
            PlutusScriptWitness langEra ver
                <$> genPlutusScriptOrReferenceInput ver
                <*> pure NoScriptDatumForMint
                <*> genHashableScriptData
                <*> genExecutionUnits

genScriptWitnessStake
    :: ScriptLanguageInEra lang era
    -> Gen (ScriptWitness WitCtxStake era)
genScriptWitnessStake langEra =
    case languageOfScriptLanguageInEra langEra of
        SimpleScriptLanguage ->
            SimpleScriptWitness langEra <$> genSimpleScriptOrReferenceInput
        (PlutusScriptLanguage ver) ->
            PlutusScriptWitness langEra ver
                <$> genPlutusScriptOrReferenceInput ver
                <*> pure NoScriptDatumForStake
                <*> genHashableScriptData
                <*> genExecutionUnits

genScriptWitnessSpend
    :: ScriptLanguageInEra lang era
    -> Gen (ScriptWitness WitCtxTxIn era)
genScriptWitnessSpend langEra =
    case languageOfScriptLanguageInEra langEra of
        SimpleScriptLanguage ->
            SimpleScriptWitness langEra <$> genSimpleScriptOrReferenceInput
        (PlutusScriptLanguage ver) ->
            PlutusScriptWitness langEra ver
                <$> genPlutusScriptOrReferenceInput ver
                <*> (ScriptDatumForTxIn . Just <$> genHashableScriptData)
                <*> genHashableScriptData
                <*> genExecutionUnits

genTxAuxScripts :: CardanoEra era -> Gen (TxAuxScripts era)
genTxAuxScripts era = withEraWitness era $ \supported ->
    frequency
        [ (1, pure TxAuxScriptsNone)
        ,
            ( 3
            , TxAuxScripts supported
                <$> scale (`div` 3) (listOf (genScriptInEra era))
            )
        ]

genTxMetadataInEra :: CardanoEra era -> Gen (TxMetadataInEra era)
genTxMetadataInEra era = withEraWitness era $ \supported ->
    oneof
        [ pure TxMetadataNone
        , TxMetadataInEra supported <$> genTxMetadata
        ]

genTxMetadata :: Gen TxMetadata
genTxMetadata =
    fmap (TxMetadata . Map.fromList) $ do
        listOf
            ( ((,) . getLarge <$> arbitrary)
                <*> genTxMetadataValue
            )

genTxMetadataValue :: Gen TxMetadataValue
genTxMetadataValue =
    sized $ \sz ->
        frequency
            [ (2, TxMetaNumber <$> genTxMetaNumber)
            , (2, TxMetaBytes <$> genTxMetaBytes)
            , (2, TxMetaText <$> genTxMetaText)
            ,
                ( sz `div` 4
                , TxMetaList <$> scale (`div` 4) genTxMetaList
                )
            ,
                ( sz `div` 4
                , TxMetaMap <$> scale (`div` 4) genTxMetaMap
                )
            ]
  where
    genTxMetaNumber :: Gen Integer
    genTxMetaNumber = do
        (Large (n :: Int64)) <- arbitrary
        pure (fromIntegral n)

    genTxMetaBytes :: Gen ByteString
    genTxMetaBytes = do
        n <- chooseInt (0, 64)
        BS.pack <$> vector n

    genTxMetaText :: Gen Text
    genTxMetaText = do
        n <- chooseInt (0, 64)
        T.pack <$> vectorOf n genAlphaNum

    genTxMetaList :: Gen [TxMetadataValue]
    genTxMetaList = do
        n <- chooseInt (0, 10)
        vectorOf n genTxMetadataValue

    genTxMetaMap :: Gen [(TxMetadataValue, TxMetadataValue)]
    genTxMetaMap = do
        n <- chooseInt (0, 10)
        vectorOf
            n
            ((,) <$> genTxMetadataValue <*> genTxMetadataValue)

genPtr :: Gen Ptr
genPtr = safePtr <$> genSlotNo32 <*> genTxIx <*> genCertIx

genTxIx :: Gen Ledger.TxIx
genTxIx = Ledger.TxIx <$> arbitrary

genCertIx :: Gen Ledger.CertIx
genCertIx = Ledger.CertIx <$> arbitrary

genStakeAddressReference :: Gen StakeAddressReference
genStakeAddressReference =
    oneof
        [ StakeAddressByValue <$> genStakeCredential
        , return NoStakeAddress
        ]

genPaymentCredential :: Gen PaymentCredential
genPaymentCredential =
    oneof
        [ byKey
        , byScript
        ]
  where
    byKey :: Gen PaymentCredential
    byKey = do
        vKey <- genVerificationKey AsPaymentKey
        return . PaymentCredentialByKey $ verificationKeyHash vKey

    byScript :: Gen PaymentCredential
    byScript = PaymentCredentialByScript <$> genScriptHash

genAddressAnyWithNetworkId :: Gen NetworkId -> Gen AddressAny
genAddressAnyWithNetworkId genNetworkId' =
    oneof
        [ AddressByron
            <$> genAddressByronWithNetworkId genNetworkId'
        , AddressShelley
            <$> genAddressShelleyWithNetworkId genNetworkId'
        ]

genAddressByronWithNetworkId
    :: Gen NetworkId -> Gen (Address ByronAddr)
genAddressByronWithNetworkId genNetworkId' =
    makeByronAddress
        <$> genNetworkId'
        <*> genVerificationKey AsByronKey

genAddressShelleyWithNetworkId
    :: Gen NetworkId -> Gen (Address ShelleyAddr)
genAddressShelleyWithNetworkId genNetworkId' =
    makeShelleyAddress
        <$> genNetworkId'
        <*> genPaymentCredential
        <*> genStakeAddressReference

genAddressAny :: Gen AddressAny
genAddressAny = genAddressAnyWithNetworkId genNetworkId

genAddressByron :: Gen (Address ByronAddr)
genAddressByron = genAddressByronWithNetworkId genNetworkId

genAddressShelley :: Gen (Address ShelleyAddr)
genAddressShelley = genAddressShelleyWithNetworkId genNetworkId

genAddressInEra :: CardanoEra era -> Gen (AddressInEra era)
genAddressInEra era = case forEraMaybeEon era of
    Nothing -> byronAddressInEra <$> genAddressByron
    Just supported ->
        oneof
            [ byronAddressInEra <$> genAddressByron
            , shelleyAddressInEra supported <$> genAddressShelley
            ]

genUnsignedQuantity :: Gen Quantity
genUnsignedQuantity = do
    n <- arbitrary @Int
    frequency
        [ (30, pure $ abs $ fromIntegral n)
        , (30, fromIntegral @Integer <$> choose (0, 1_000_000_000_000))
        , (30, fromIntegral <$> arbitrary @Word64)
        ]

genTxOutValue :: CardanoEra era -> Gen (TxOutValue era)
genTxOutValue era = case era of
    DijkstraEra ->
        TxOutValueShelleyBased ShelleyBasedEraDijkstra
            . Api.toLedgerValue @Api.DijkstraEra MaryEraOnwardsDijkstra
            <$> genValueForTxOut
    ConwayEra ->
        TxOutValueShelleyBased ShelleyBasedEraConway
            . Api.toLedgerValue @ConwayEra MaryEraOnwardsConway
            <$> genValueForTxOut
    BabbageEra ->
        TxOutValueShelleyBased ShelleyBasedEraBabbage
            . Api.toLedgerValue @BabbageEra MaryEraOnwardsBabbage
            <$> genValueForTxOut
    _ -> error "genTxOutValue: unsupported era"

genTxOut :: CardanoEra era -> Gen (TxOut ctx era)
genTxOut era =
    TxOut
        <$> genAddressInEra era
        <*> genTxOutValue era
        <*> genTxOutDatum era
        <*> genReferenceScript era

genTxOutDatum :: CardanoEra era -> Gen (TxOutDatum ctx era)
genTxOutDatum era = withEraWitness era $ \supported ->
    oneof
        [ pure TxOutDatumNone
        , TxOutDatumHash supported <$> genHashScriptData
        ]

genReferenceScript :: CardanoEra era -> Gen (ReferenceScript era)
genReferenceScript era = withEraWitness era $ \supported ->
    oneof
        [ pure ReferenceScriptNone
        , ReferenceScript supported <$> genScriptInAnyLang (Just era)
        ]

mkDummyHash
    :: forall h a. (Crypto.HashAlgorithm h) => Int -> Crypto.Hash h a
mkDummyHash = coerce . Crypto.hashWithSerialiser @h CBOR.toCBOR

genHashScriptData :: Gen (Cardano.Api.Hash ScriptData)
genHashScriptData =
    ScriptDataHash . unsafeMakeSafeHash . mkDummyHash
        <$> (scale (`mod` 10) arbitrary)

genNat :: Gen Natural
genNat = do
    Large (n :: Word64) <- arbitrary
    pure $ fromIntegral n

genLarge :: (Integral a, Bounded a) => Gen a
genLarge = do
    Large (n :: a) <- arbitrary
    pure n

genRational :: Gen Rational
genRational =
    (\d -> ratioToRational (1 % d)) <$> genDenominator
  where
    genDenominator :: Gen Word64
    genDenominator = do
        (Positive (Large n)) <- arbitrary
        pure n

    ratioToRational :: Ratio Word64 -> Rational
    ratioToRational = toRational

-- TODO: consolidate this back to just genRational once this is merged:
-- https://github.com/IntersectMBO/cardano-ledger/pull/2330
genRationalInt64 :: Gen Rational
genRationalInt64 =
    (\d -> ratioToRational (1 % d)) <$> genDenominator
  where
    genDenominator :: Gen Int64
    genDenominator = do
        (Positive (Large n)) <- arbitrary
        pure n

    ratioToRational :: Ratio Int64 -> Rational
    ratioToRational = toRational

genPraosNonce :: Gen PraosNonce
genPraosNonce = makePraosNonce <$> arbitrary

genEpochNo :: Gen EpochNo
genEpochNo = EpochNo <$> arbitrary

genCostModel :: Language -> Gen CostModel
genCostModel language = do
    let costModelParamsValues = case language of
            PlutusV1 -> snd <$> V1.costModelParamsForTesting
            PlutusV2 -> snd <$> V2.costModelParamsForTesting
            PlutusV3 -> snd <$> V3.costModelParamsForTesting
            PlutusV4 -> snd <$> V3.costModelParamsForTesting

    eCostModel <-
        Alonzo.mkCostModel language
            <$> mapM
                (const $ fromIntegral <$> chooseInteger (0, 5_000))
                costModelParamsValues
    case eCostModel of
        Left err -> error $ "genCostModel: " ++ show err
        Right cModel -> return . CostModel $ Alonzo.getCostModelParams cModel

genPlutusLanguage :: Gen Language
genPlutusLanguage = elements [PlutusV1, PlutusV2, PlutusV3]

genCostModels :: Gen (Map AnyPlutusScriptVersion CostModel)
genCostModels = do
    n <- chooseInt (0, length plutusVersions)
    costModels <-
        for (take n plutusVersions) $ \lang ->
            (fromLanguage lang,) <$> genCostModel lang
    pure $ Map.fromList costModels
  where
    plutusVersions :: [Language]
    plutusVersions = [PlutusV1, PlutusV2, PlutusV3]

    fromLanguage :: Language -> AnyPlutusScriptVersion
    fromLanguage = toEnum . fromEnum

genExecutionUnitPrices :: Gen ExecutionUnitPrices
genExecutionUnitPrices = ExecutionUnitPrices <$> genRational <*> genRational

-- | Dummy value suitable for being included in the pre-image of the script
-- integrity hash.
{-# NOINLINE protocolParametersForHashing #-}
protocolParametersForHashing
    :: ShelleyBasedEra era
    -> LedgerProtocolParameters era
protocolParametersForHashing = \case
    ShelleyBasedEraShelley -> LedgerProtocolParameters emptyPParams
    ShelleyBasedEraAllegra -> LedgerProtocolParameters emptyPParams
    ShelleyBasedEraMary -> LedgerProtocolParameters emptyPParams
    ShelleyBasedEraAlonzo -> LedgerProtocolParameters emptyPParams
    ShelleyBasedEraBabbage -> LedgerProtocolParameters emptyPParams
    ShelleyBasedEraConway -> LedgerProtocolParameters emptyPParams
    ShelleyBasedEraDijkstra -> LedgerProtocolParameters emptyPParams

genValidProtocolVersion :: Gen (Natural, Natural)
genValidProtocolVersion = do
    major <- fromIntegral @Int <$> choose (0, 9)
    minor <- genNat
    pure (major, minor)

genInterval :: Gen Ledger.EpochInterval
genInterval = Ledger.EpochInterval <$> arbitrary

genWitnessNetworkIdOrByronAddress
    :: Gen WitnessNetworkIdOrByronAddress
genWitnessNetworkIdOrByronAddress =
    oneof
        [ WitnessNetworkId <$> genNetworkId
        , WitnessByronAddress <$> genAddressByron
        ]

genByronKeyWitness :: Gen (KeyWitness ByronEra)
genByronKeyWitness = do
    pmId <- hedgehog genProtocolMagicId
    txinWitness <- hedgehog $ genVKWitness pmId
    return $ ByronKeyWitness txinWitness

genShelleyWitnessSigningKey :: Gen ShelleyWitnessSigningKey
genShelleyWitnessSigningKey =
    oneof
        [ WitnessPaymentKey
            <$> genSigningKey AsPaymentKey
        , WitnessPaymentExtendedKey
            <$> genSigningKey AsPaymentExtendedKey
        , WitnessStakeKey
            <$> genSigningKey AsStakeKey
        , WitnessStakeExtendedKey
            <$> genSigningKey AsStakeExtendedKey
        , WitnessStakePoolKey
            <$> genSigningKey AsStakePoolKey
        , WitnessGenesisKey
            <$> genSigningKey AsGenesisKey
        , WitnessGenesisExtendedKey
            <$> genSigningKey AsGenesisExtendedKey
        , WitnessGenesisDelegateKey
            <$> genSigningKey AsGenesisDelegateKey
        , WitnessGenesisDelegateExtendedKey
            <$> genSigningKey AsGenesisDelegateExtendedKey
        , WitnessGenesisUTxOKey
            <$> genSigningKey AsGenesisUTxOKey
        ]

genPoolId :: Gen Exp.PoolId
genPoolId = genVerificationKeyHash AsStakePoolKey

genMIRPot :: Gen Compat.MIRPot
genMIRPot = elements [Compat.ReservesMIR, Compat.TreasuryMIR]

genMIRTarget :: Gen Compat.MIRTarget
genMIRTarget = error "TODO conway: genMIRTarget"

genStakePoolMetadata :: Gen Exp.StakePoolMetadata
genStakePoolMetadata =
    Exp.StakePoolMetadata
        <$> genName
        <*> genDescription
        <*> genTicker
        <*> genHomepage
  where
    genName :: Gen T.Text
    genName = do
        -- There is a limit of 50 characters on the name
        n <- chooseInt (0, 50)
        T.pack <$> vector n

    genDescription :: Gen T.Text
    genDescription = do
        -- There is a overall limit of 512 bytes for metadata
        n <- chooseInt (0, 64)
        T.pack <$> vector n

    genTicker :: Gen T.Text
    genTicker = do
        n <- chooseInt (3, 5)
        T.pack <$> vector n

    genHomepage :: Gen T.Text
    genHomepage = do
        -- There is a limit of 64 bytes on the size of the URL
        scheme <-
            elements
                [ "http://"
                , "https://"
                ]
        host <- T.pack <$> vectorOf 10 genAlphaNum
        domain <-
            elements
                [ ".com"
                , ".net"
                , ".org"
                ]
        elements
            [ ""
            , scheme <> host <> domain
            ]

instance ToJSON Exp.StakePoolMetadata where
    toJSON (Exp.StakePoolMetadata name description ticker homepage) =
        Aeson.object
            [ "name" .= name
            , "description" .= description
            , "ticker" .= ticker
            , "homepage" .= homepage
            ]

genStakePoolMetadataReference :: Gen Exp.StakePoolMetadataReference
genStakePoolMetadataReference = do
    meta@(Exp.StakePoolMetadata _name _desc _ticker homepage) <-
        genStakePoolMetadata
    pure
        $ Exp.StakePoolMetadataReference homepage (hashStakePoolMetadata meta)
  where
    hashStakePoolMetadata
        :: Exp.StakePoolMetadata -> Hash Exp.StakePoolMetadata
    hashStakePoolMetadata meta = do
        let json = Aeson.encode meta
        case Exp.validateAndHashStakePoolMetadata (BL.toStrict json) of
            Left err ->
                error
                    $ "genStakePoolMetadata generated an invalid stake pool metadata: "
                        <> show err
            Right (_meta, metaHash) ->
                metaHash

genStakePoolRelay :: Gen Exp.StakePoolRelay
genStakePoolRelay = do
    relay <- genLedgerStakePoolRelay
    pure $ case relay of
        Ledger.SingleHostAddr mPort mIPv4 mIPv6 ->
            Exp.StakePoolRelayIp
                (Base.unIPv4 <$> strictMaybeToMaybe mIPv4)
                (Base.unIPv6 <$> strictMaybeToMaybe mIPv6)
                (castPort <$> strictMaybeToMaybe mPort)
        Ledger.SingleHostName mPort dnsName ->
            Exp.StakePoolRelayDnsARecord
                (T.encodeUtf8 . Ledger.dnsToText $ dnsName)
                (castPort <$> strictMaybeToMaybe mPort)
        Ledger.MultiHostName dnsName ->
            Exp.StakePoolRelayDnsSrvRecord
                (T.encodeUtf8 . Ledger.dnsToText $ dnsName)
  where
    castPort :: Ledger.Port -> PortNumber
    castPort = fromInteger . toInteger . Ledger.portToWord16

    -- See https://github.com/IntersectMBO/cardano-ledger-1-tech-writing-tweaks/blob/2de173e8574ab079c9e18013d7906c20a70a7251/eras/shelley/test-suite/src/Test/Cardano/Ledger/Shelley/Serialisation/Generators/Genesis.hs#L113
    genLedgerStakePoolRelay :: Gen Ledger.StakePoolRelay
    genLedgerStakePoolRelay =
        oneof
            [ Ledger.SingleHostAddr
                <$> genStrictMaybe genPort
                <*> genStrictMaybe genIPv4
                <*> genStrictMaybe genIPv6
            , Ledger.SingleHostName
                <$> genStrictMaybe genPort
                <*> genDnsName
            , Ledger.MultiHostName
                <$> genDnsName
            ]

    genDnsName :: Gen Ledger.DnsName
    genDnsName = do
        txtLength <- choose (1, 63)
        txt <- T.pack <$> vectorOf txtLength arbitraryASCIIChar
        case Ledger.textToDns 64 txt of
            Nothing -> error "wrong generator for DnsName"
            Just dns -> return dns

    genIPv4 :: Gen Base.IPv4
    genIPv4 = Base.mkIPv4 . fromHostAddress <$> arbitraryBoundedIntegral

    genIPv6 :: Gen Base.IPv6
    genIPv6 = do
        w1 <- arbitraryBoundedIntegral
        w2 <- arbitraryBoundedIntegral
        w3 <- arbitraryBoundedIntegral
        w4 <- arbitraryBoundedIntegral
        pure $ Base.mkIPv6 $ fromHostAddress6 (w1, w2, w3, w4)

    genPort :: Gen Ledger.Port
    genPort = Ledger.Port <$> arbitraryBoundedIntegral

genStakePoolParameters
    :: ShelleyBasedEra era -> Gen Exp.StakePoolParameters
genStakePoolParameters sbe =
    Exp.StakePoolParameters
        <$> genPoolId
        <*> genVerificationKeyHash AsVrfKey
        <*> ( case sbe of
                ShelleyBasedEraDijkstra -> arbitrary
                _ -> pure Nothing
            )
        <*> genCoin
        <*> genRational
        <*> genStakeAddress
        <*> genCoin
        <*> scale (`div` 3) (listOf (genVerificationKeyHash AsStakeKey))
        <*> scale (`div` 3) (listOf genStakePoolRelay)
        <*> liftArbitrary genStakePoolMetadataReference

genTxCertificate
    :: forall era
     . ShelleyBasedEra era
    -> Gen (Exp.Certificate (Api.ShelleyLedgerEra era))
genTxCertificate sbe =
    Api.shelleyBasedEraConstraints sbe
        $ oneof
            [ Compat.makeStakeAddressRegistrationCertificate
                <$> genStakeRegistrationRequirements sbe
            , genStakeAddressUnregistrationCertificate sbe
            , Compat.makeStakeAddressDelegationCertificate
                <$> genStakeCredential
                <*> genDelegatee sbe
            , Compat.makeStakePoolRegistrationCertificate
                . Exp.toShelleyPoolParams
                <$> genStakePoolParameters sbe
            , Compat.makeStakePoolRetirementCertificate
                <$> genPoolId
                <*> genEpochNo
            ]
  where
    genStakeRegistrationRequirements
        :: ShelleyBasedEra era
        -> Gen (Compat.StakeRegistrationRequirements era)
    genStakeRegistrationRequirements = \case
        ShelleyBasedEraShelley -> genStakeCredential
        ShelleyBasedEraAllegra -> genStakeCredential
        ShelleyBasedEraMary -> genStakeCredential
        ShelleyBasedEraAlonzo -> genStakeCredential
        ShelleyBasedEraBabbage -> genStakeCredential
        ShelleyBasedEraConway ->
            Compat.StakeCredentialAndDeposit
                <$> genStakeCredential
                <*> genCoin
        ShelleyBasedEraDijkstra ->
            Compat.StakeCredentialAndDeposit
                <$> genStakeCredential
                <*> genCoin

    -- cardano-api 11.6.0.0 dropped ShelleyEraTxCert from
    -- ShelleyBasedEraConstraints and put it on the certificate constructors.
    -- ShelleyEraTxCert carries AtMostEra "Conway", so the legacy
    -- unregistration certificate cannot be built for Dijkstra; that era uses
    -- the deposit-carrying form, mirroring genStakeRegistrationRequirements.
    genStakeAddressUnregistrationCertificate
        :: ShelleyBasedEra era
        -> Gen (Exp.Certificate (Api.ShelleyLedgerEra era))
    genStakeAddressUnregistrationCertificate = \case
        ShelleyBasedEraShelley -> unRegNoDeposit
        ShelleyBasedEraAllegra -> unRegNoDeposit
        ShelleyBasedEraMary -> unRegNoDeposit
        ShelleyBasedEraAlonzo -> unRegNoDeposit
        ShelleyBasedEraBabbage -> unRegNoDeposit
        ShelleyBasedEraConway -> unRegNoDeposit
        ShelleyBasedEraDijkstra -> unRegWithDeposit
      where
        unRegNoDeposit
            :: forall e
             . ( Api.IsShelleyBasedEra e
               , Ledger.ShelleyEraTxCert (Api.ShelleyLedgerEra e)
               )
            => Gen (Exp.Certificate (Api.ShelleyLedgerEra e))
        unRegNoDeposit =
            Compat.makeStakeAddressUnregistrationCertificate
                <$> genStakeCredential

        unRegWithDeposit
            :: Gen (Exp.Certificate (Api.ShelleyLedgerEra Api.DijkstraEra))
        unRegWithDeposit =
            fmap Exp.Certificate
                $ Ledger.mkUnRegDepositTxCert
                    . Api.toShelleyStakeCredential
                    <$> genStakeCredential
                    <*> genCoin

    genDelegatee
        :: ShelleyBasedEra era -> Gen (Compat.Delegatee era)
    genDelegatee = \case
        ShelleyBasedEraShelley -> genPoolId
        ShelleyBasedEraAllegra -> genPoolId
        ShelleyBasedEraMary -> genPoolId
        ShelleyBasedEraAlonzo -> genPoolId
        ShelleyBasedEraBabbage -> genPoolId
        ShelleyBasedEraConway -> genConwayDelegatee
        ShelleyBasedEraDijkstra -> genConwayDelegatee

genTxCertificates
    :: CardanoEra era -> Gen (TxCertificates BuildTx era)
genTxCertificates era = withEraWitness era $ \sbe -> do
    let stakingCore =
            (,)
                <$> genStakeCredential
                <*> genWitnessStake era
        staking = BuildTxWith <$> oneof [pure Nothing, Just <$> stakingCore]
        stakingCertificate = do
            cert <- genTxCertificate sbe
            stake <- staking
            pure (cert, stake)
        certificates =
            scale (`div` 3)
                $ TxCertificates sbe . OMap.fromList
                    <$> listOf stakingCertificate
    oneof
        [ pure TxCertificatesNone
        , certificates
        ]

genProtocolParametersUpdate
    :: ShelleyToBabbageEra era -> Gen (EraBasedProtocolParametersUpdate era)
genProtocolParametersUpdate = \case
    ShelleyToBabbageEraShelley ->
        ShelleyEraBasedProtocolParametersUpdate
            <$> genCommonProtocolParametersUpdate
            <*> genDeprecatedAfterMaryPParams
            <*> genDeprecatedAfterBabbagePParams
            <*> genShelleyToAlonzoPParams
    ShelleyToBabbageEraAllegra ->
        AllegraEraBasedProtocolParametersUpdate
            <$> genCommonProtocolParametersUpdate
            <*> genDeprecatedAfterMaryPParams
            <*> genShelleyToAlonzoPParams
            <*> genDeprecatedAfterBabbagePParams
    ShelleyToBabbageEraMary ->
        MaryEraBasedProtocolParametersUpdate
            <$> genCommonProtocolParametersUpdate
            <*> genDeprecatedAfterMaryPParams
            <*> genShelleyToAlonzoPParams
            <*> genDeprecatedAfterBabbagePParams
    ShelleyToBabbageEraAlonzo ->
        AlonzoEraBasedProtocolParametersUpdate
            <$> genCommonProtocolParametersUpdate
            <*> genShelleyToAlonzoPParams
            <*> genAlonzoOnwardsPParams
            <*> genDeprecatedAfterBabbagePParams
    ShelleyToBabbageEraBabbage ->
        BabbageEraBasedProtocolParametersUpdate
            <$> genCommonProtocolParametersUpdate
            <*> genAlonzoOnwardsPParams
            <*> genDeprecatedAfterBabbagePParams
            <*> genIntroducedInBabbagePParams

genCommonProtocolParametersUpdate
    :: Gen CommonProtocolParametersUpdate
genCommonProtocolParametersUpdate =
    CommonProtocolParametersUpdate
        <$> genStrictMaybe genCoinPerByte
        <*> genStrictMaybe genCoin
        <*> genStrictMaybe genLarge
        <*> genStrictMaybe genLarge
        <*> genStrictMaybe genLarge
        <*> genStrictMaybe genCoin
        <*> genStrictMaybe genCoin
        <*> genStrictMaybe genInterval
        <*> genStrictMaybe (fromIntegral <$> genNat)
        <*> genStrictMaybe genNonNegativeInterval
        <*> genStrictMaybe genUnitInterval
        <*> genStrictMaybe genUnitInterval
        <*> genStrictMaybe genCoin

genShelleyToAlonzoPParams :: Gen (ShelleyToAlonzoPParams era)
genShelleyToAlonzoPParams =
    ShelleyToAlonzoPParams
        <$> genStrictMaybe (toLedgerNonce <$> liftArbitrary genPraosNonce)
        <*> genStrictMaybe genUnitInterval

genDeprecatedAfterMaryPParams :: Gen (DeprecatedAfterMaryPParams era)
genDeprecatedAfterMaryPParams =
    DeprecatedAfterMaryPParams <$> genStrictMaybe genCoin

genDeprecatedAfterBabbagePParams
    :: Gen (DeprecatedAfterBabbagePParams era)
genDeprecatedAfterBabbagePParams =
    DeprecatedAfterBabbagePParams <$> genStrictMaybe genProtVer

genAlonzoOnwardsPParams :: Gen (AlonzoOnwardsPParams era)
genAlonzoOnwardsPParams =
    AlonzoOnwardsPParams
        <$> genStrictMaybe genLedgerCostModels
        <*> genStrictMaybe genLedgerPrices
        <*> genStrictMaybe (toAlonzoExUnits <$> genExecutionUnits)
        <*> genStrictMaybe (toAlonzoExUnits <$> genExecutionUnits)
        <*> genStrictMaybe arbitrary
        <*> genStrictMaybe arbitrary
        <*> genStrictMaybe arbitrary

genIntroducedInBabbagePParams :: Gen (IntroducedInBabbagePParams era)
genIntroducedInBabbagePParams =
    IntroducedInBabbagePParams <$> genStrictMaybe genCoinPerByte

genStrictMaybe :: Gen a -> Gen (Ledger.StrictMaybe a)
genStrictMaybe gen = Ledger.maybeToStrictMaybe <$> liftArbitrary gen

genCoinPerByte :: Gen Ledger.CoinPerByte
genCoinPerByte = Ledger.CoinPerByte . Ledger.compactCoinOrError <$> genCoin

genProtVer :: Gen Ledger.ProtVer
genProtVer = do
    (major, minor) <- genValidProtocolVersion
    case Ledger.mkVersion32 @Maybe (fromIntegral major) of
        Nothing -> error "genProtVer: invalid protocol major version"
        Just version -> pure $ Ledger.ProtVer version (fromIntegral minor)

genUnitInterval :: Gen Ledger.UnitInterval
genUnitInterval =
    fromMaybe (error "genUnitInterval: rational out of bounds")
        . Ledger.boundRational
        <$> genRational

genNonNegativeInterval :: Gen Ledger.NonNegativeInterval
genNonNegativeInterval =
    fromMaybe (error "genNonNegativeInterval: rational out of bounds")
        . Ledger.boundRational
        <$> genRational

genLedgerCostModels :: Gen Alonzo.CostModels
genLedgerCostModels =
    either (error . show) id . toAlonzoCostModels <$> genCostModels

genLedgerPrices :: Gen Alonzo.Prices
genLedgerPrices =
    either (error . show) id . toAlonzoPrices <$> genExecutionUnitPrices

genUpdateProposal :: CardanoEra era -> Gen (TxUpdateProposal era)
genUpdateProposal era = case forEraMaybeEon era of
    Nothing -> pure TxUpdateProposalNone
    Just (supported :: ShelleyToBabbageEra era) ->
        frequency
            [ (95, pure TxUpdateProposalNone)
            ,
                ( 5
                , TxUpdateProposal supported
                    <$> ( ( UpdateProposal . Map.fromList
                                <$> scale
                                    (`div` 3)
                                    ( listOf
                                        ( (,)
                                            <$> genVerificationKeyHash AsGenesisKey
                                            <*> genProtocolParametersUpdate
                                                supported
                                        )
                                    )
                          )
                            <*> genEpochNo
                        )
                )
            ]

-- | Generate a 'Featured' for the given 'CardanoEra' with the provided generator.
genFeaturedInEra
    :: (Functor f)
    => eon era
    -> f a
    -> f (Featured eon era a)
genFeaturedInEra witness gen =
    Featured witness <$> gen

-- | Generate a 'Featured' for the given 'CardanoEra' with the provided generator.
genMaybeFeaturedInEra
    :: (Applicative f)
    => (Eon eon)
    => (eon era -> f a)
    -> CardanoEra era
    -> f (Maybe (Featured eon era a))
genMaybeFeaturedInEra f =
    inEonForEra (pure Nothing) $ \w ->
        fmap Just (genFeaturedInEra w (f w))

genProposals
    :: forall era
     . ConwayEraOnwards era
    -> Gen (TxProposalProcedures BuildTx era)
genProposals w =
    conwayEraOnwardsConstraints w
        $ pure
        $ mkTxProposalProcedures []

genVotingProcedures
    :: ConwayEraOnwards era
    -> Gen (TxVotingProcedures BuildTx era)
genVotingProcedures w = conwayEraOnwardsConstraints w
    $ case mkTxVotingProcedures [] of
        Right vp -> pure vp
        Left _ -> pure TxVotingProceduresNone

genTxBodyContent :: CardanoEra era -> Gen (TxBodyContent BuildTx era)
genTxBodyContent era = withEraWitness era $ \sbe -> do
    txIns <- scale (`div` 3) $ do
        txIns <- listOf1 genTxIn
        ctxs <- vectorOf (length txIns) (genWitnessSpend era)
        pure $ zip txIns (BuildTxWith <$> ctxs)
    txOuts <- scale (`div` 3) $ listOf1 $ genTxOut era
    txFee <- genTxFee era
    txMetadata <- genTxMetadataInEra era
    txAuxScripts <- genTxAuxScripts era
    txWithdrawals <- genTxWithdrawals era
    txCertificates <- genTxCertificates era
    txUpdateProposal <- genUpdateProposal era
    txMintValue <- genTxMintValue era
    txScriptValidity <- genTxScriptValidity era
    txExtraKeyWits <- genExtraKeyWitnesses era
    txTotalCollateral <- genTxTotalCollateral era
    txReturnCollateral <- genTxReturnCollateral era
    txValidityLowerBound <- genTxValidityLowerBound era
    txValidityUpperBound <- genTxValidityUpperBound era
    txProposalProcedures <- genMaybeFeaturedInEra genProposals era
    txVotingProcedures <- genMaybeFeaturedInEra genVotingProcedures era
    txCurrentTreasuryValue <-
        genMaybeFeaturedInEra (const (pure <$> genCoin)) era
    txTreasuryDonation <- genMaybeFeaturedInEra (const genCoin) era
    let
        txBody =
            TxBodyContent
                { Api.txIns
                , Api.txOuts
                , -- NOTE: We are adding collateral at a later step, despite only
                  -- generating @TxInsCollateralNone@ here. This seems to be because
                  -- the generation currently is dependent on
                  -- @collectTxBodyScriptWitnesses txBody@.
                  Api.txInsCollateral = TxInsCollateralNone
                , -- TODO add proper generator, perhaps as part of ADP-1655
                  Api.txInsReference = TxInsReferenceNone
                , Api.txTotalCollateral
                , Api.txReturnCollateral
                , Api.txFee
                , -- , Api.txValidityRange
                  Api.txMetadata
                , Api.txAuxScripts
                , Api.txExtraKeyWits
                , Api.txProtocolParams = BuildTxWith Nothing
                , Api.txWithdrawals
                , Api.txCertificates
                , Api.txUpdateProposal
                , Api.txMintValue
                , Api.txScriptValidity
                , Api.txValidityLowerBound
                , Api.txValidityUpperBound
                , Api.txProposalProcedures
                , Api.txVotingProcedures
                , Api.txCurrentTreasuryValue
                , Api.txTreasuryDonation
                }

    let witnesses = collectTxBodyScriptWitnesses sbe txBody
        pparams = BuildTxWith $ Just $ protocolParametersForHashing sbe
    -- No use of a script language means no need for collateral
    if Set.null (languages witnesses)
        then do
            collateral <- genTxInsCollateral era
            pure
                txBody
                    { Api.txProtocolParams = pparams
                    , Api.txInsCollateral = collateral
                    }
        else do
            collateral <-
                case forEraMaybeEon era of
                    Nothing -> pure TxInsCollateralNone
                    Just supported ->
                        TxInsCollateral supported
                            <$> frequency
                                [ (95, return [])
                                , (5, listOf genTxIn)
                                ]
            pure
                txBody
                    { Api.txProtocolParams = pparams
                    , Api.txInsCollateral = collateral
                    }
  where
    languages :: [(a, AnyScriptWitness era)] -> Set AnyPlutusScriptVersion
    languages witnesses =
        Set.fromList
            [ AnyPlutusScriptVersion v
            | (_, AnyScriptWitness (PlutusScriptWitness _ v _ _ _ _)) <- witnesses
            ]

genTxBody :: CardanoEra era -> Gen (TxBody era)
genTxBody era = withEraWitness era $ \se -> do
    res <- createTransactionBody se <$> genTxBodyContent era
    case res of
        Left err -> error (displayError err)
        Right txBody -> pure txBody

displayError :: TxBodyError -> String
displayError = show

-- | Similar to 'genTxBody', but with a distribution better suitable for testing
-- balancing.
genTxBodyForBalancing :: CardanoEra era -> Gen (TxBody era)
genTxBodyForBalancing era = withEraWitness era $ \se -> do
    res <- createTransactionBody se <$> genStrippedContent
    case res of
        Left err -> error (displayError err)
        Right txBody -> pure txBody
  where
    genStrippedContent = do
        content <- genTxBodyContent era
        genShouldStrip >>= \case
            True ->
                pure
                    $ content
                        { txInsCollateral = case txInsCollateral content of
                            TxInsCollateralNone -> TxInsCollateralNone
                            TxInsCollateral colInEra _ -> TxInsCollateral colInEra []
                        }
            False -> pure content
    genShouldStrip = frequency [(90, pure True), (10, pure False)]

genWitnesses :: CardanoEra era -> TxBody era -> Gen [KeyWitness era]
genWitnesses era body =
    case forEraMaybeEon era of
        Nothing -> error "unsupported era"
        Just se -> do
            let
                genShelley =
                    makeShelleyKeyWitness se body <$> genShelleyWitnessSigningKey
                genBootstrap =
                    makeShelleyBootstrapWitness se
                        <$> genWitnessNetworkIdOrByronAddress
                        <*> pure body
                        <*> genSigningKey AsByronKey
            bsWits <-
                frequency
                    [ (3, scale (`div` 3) $ listOf1 genBootstrap)
                    , (1, pure [])
                    ]
            keyWits <-
                frequency
                    [ (3, scale (`div` 3) $ listOf1 genShelley)
                    , (1, pure [])
                    ]
            return $ bsWits ++ keyWits

genWitness :: CardanoEra era -> TxBody era -> Gen (KeyWitness era)
genWitness era body =
    case forEraMaybeEon era of
        Nothing -> error "unsupported era"
        Just se ->
            oneof
                [ makeShelleyBootstrapWitness se
                    <$> genWitnessNetworkIdOrByronAddress
                    <*> pure body
                    <*> genSigningKey AsByronKey
                , makeShelleyKeyWitness se body <$> genShelleyWitnessSigningKey
                ]

genTxInEra :: forall era. CardanoEra era -> Gen (Tx era)
genTxInEra era = do
    body <- genTxBody era
    makeSignedTransaction
        <$> genWitnesses era body
        <*> pure body

genTx :: Gen (InAnyCardanoEra Tx)
genTx =
    oneof
        [ InAnyCardanoEra ByronEra <$> genTxInEra ByronEra
        , InAnyCardanoEra ShelleyEra <$> genTxInEra ShelleyEra
        , InAnyCardanoEra MaryEra <$> genTxInEra MaryEra
        , InAnyCardanoEra AllegraEra <$> genTxInEra AllegraEra
        , InAnyCardanoEra AlonzoEra <$> genTxInEra AlonzoEra
        , InAnyCardanoEra BabbageEra <$> genTxInEra BabbageEra
        ]

-- TODO: Generate txs with no inputs
-- TODO: Generate txs with existing key witnesses
-- TODO: Generate txs with no outputs
genTxForBalancing :: forall era. CardanoEra era -> Gen (Tx era)
genTxForBalancing era = makeSignedTransaction [] <$> genTxBodyForBalancing era

--------------------------------------------------------------------------------
-- Assisting ledger generators
--------------------------------------------------------------------------------

genKeyHash :: Gen (Ledger.KeyHash keyRole)
genKeyHash =
    Ledger.KeyHash
        . fromMaybe (error "genKeyHash: invalid hash")
        . Crypto.hashFromBytes
        . BS.pack
        <$> vectorOf 28 arbitrary

genCredential :: Gen (Ledger.Credential keyRole)
genCredential =
    oneof
        [ Ledger.KeyHashObj <$> genKeyHash
        , Ledger.ScriptHashObj <$> genLedgerScriptHash
        ]

genLedgerScriptHash :: Gen Ledger.ScriptHash
genLedgerScriptHash =
    Ledger.ScriptHash
        . fromMaybe (error "genKeyHash: invalid hash")
        . Crypto.hashFromBytes
        . BS.pack
        <$> vectorOf 28 arbitrary

genConwayDelegatee :: Gen Ledger.Delegatee
genConwayDelegatee =
    oneof
        [ Ledger.DelegStake <$> genKeyHash
        , Ledger.DelegVote <$> genDRep
        , Ledger.DelegStakeVote <$> genKeyHash <*> genDRep
        ]

genDRep :: Gen Ledger.DRep
genDRep =
    oneof
        [ DRepCredential <$> genCredential
        , pure DRepAlwaysAbstain
        , pure DRepAlwaysNoConfidence
        ]
