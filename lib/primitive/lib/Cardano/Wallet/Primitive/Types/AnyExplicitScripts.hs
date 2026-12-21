{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase #-}

module Cardano.Wallet.Primitive.Types.AnyExplicitScripts
    ( AnyExplicitScript (..)
    , changeRoleInAnyExplicitScript
    )
where

import Cardano.Address.KeyHash
    ( KeyHash (KeyHash)
    , KeyRole
    )
import Cardano.Address.Script
    ( Script
    )
import Cardano.Wallet.Primitive.Types.TokenMapWithScripts
    ( NativeRequirement (..)
    , PlutusScriptInfo
    , ScriptReference
    , traverseScript
    )
import Control.DeepSeq
    ( NFData
    )
import Data.Functor.Identity (Identity (..))
import GHC.Generics
    ( Generic
    )
import Prelude

data AnyExplicitScript
    = NativeExplicitScript !(Script KeyHash) !ScriptReference
    | GuardedExplicitScript !(Script NativeRequirement) !ScriptReference
    | PlutusExplicitScript !PlutusScriptInfo !ScriptReference
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

changeRoleInAnyExplicitScript
    :: KeyRole
    -> AnyExplicitScript
    -> AnyExplicitScript
changeRoleInAnyExplicitScript newrole = \case
    NativeExplicitScript script ref ->
        NativeExplicitScript
            (runIdentity $ traverseScript (Identity . change) script)
            ref
    GuardedExplicitScript script ref ->
        GuardedExplicitScript
            (runIdentity $ traverseScript (Identity . changeLeaf) script)
            ref
    PlutusExplicitScript _ _ -> error "wrong usage"
  where
    change (KeyHash _ payload) = KeyHash newrole payload
    changeLeaf (Signature key) = Signature (change key)
    changeLeaf guard = guard
