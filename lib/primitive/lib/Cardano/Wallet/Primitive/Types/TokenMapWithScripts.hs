{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

module Cardano.Wallet.Primitive.Types.TokenMapWithScripts
    ( TokenMapWithScripts (..)
    , emptyTokenMapWithScripts
    , AnyScript (..)
    , NativeRequirement (..)
    , traverseScript
    , signatureKeys
    , signatureOnly
    , PlutusScriptInfo (..)
    , PlutusVersion (..)
    , ScriptReference (..)
    , ReferenceInput (..)
    )
where

import Cardano.Address.KeyHash
    ( KeyHash
    )
import Cardano.Address.Script
    ( Script (..)
    , ScriptHash
    , foldScript
    )
import Cardano.Wallet.Primitive.Types.TokenMap
    ( TokenMap
    )
import Cardano.Wallet.Primitive.Types.TokenPolicyId
    ( TokenPolicyId
    )
import Cardano.Wallet.Primitive.Types.Tx.TxIn
    ( TxIn
    )
import Control.DeepSeq
    ( NFData
    )
import Data.ByteString (ByteString)
import Data.Map.Strict
    ( Map
    )
import Data.Text.Class
    ( FromText (..)
    , TextDecodingError (TextDecodingError)
    , ToText (..)
    )
import GHC.Generics
    ( Generic
    )
import Prelude

import qualified Data.Map.Strict as Map

data PlutusVersion
    = PlutusVersionV1
    | PlutusVersionV2
    | PlutusVersionV3
    | PlutusVersionV4
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

instance ToText PlutusVersion where
    toText PlutusVersionV1 = "v1"
    toText PlutusVersionV2 = "v2"
    toText PlutusVersionV3 = "v3"
    toText PlutusVersionV4 = "v4"

instance FromText PlutusVersion where
    fromText txt = case txt of
        "v1" -> Right PlutusVersionV1
        "v2" -> Right PlutusVersionV2
        "v3" -> Right PlutusVersionV3
        "v4" -> Right PlutusVersionV4
        _ ->
            Left
                $ TextDecodingError
                $ unwords
                    [ "I couldn't parse the given plutus version."
                    , "I am expecting one of the words 'v1', 'v2',"
                    , "'v3' or 'v4'."
                    ]

data PlutusScriptInfo = PlutusScriptInfo
    { languageVersion :: PlutusVersion
    , scriptHash :: ScriptHash
    }
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

newtype ReferenceInput = ReferenceInput TxIn
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

-- | ScriptReference depicts whether the script is referenced via spending
-- and is bound to be used in the same transaction or is referenced via
-- reference inputs and is to be used in other transactions. The the latter
-- case the script is referenced in other trasactions
data ScriptReference
    = ViaSpending
    | ViaReferenceInput ReferenceInput
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

-- | A guard checks membership in the transaction's guard set. Neither
-- kind of credential is a request for a signature on this script.
data NativeRequirement
    = Signature KeyHash
    | GuardKeyHash ByteString
    | GuardScriptHash ByteString
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

signatureKeys :: Script NativeRequirement -> [KeyHash]
signatureKeys = foldScript collect []
  where
    collect (Signature key) keys = key : keys
    collect _ keys = keys

signatureOnly :: NativeRequirement -> Maybe KeyHash
signatureOnly (Signature key) = Just key
signatureOnly (GuardKeyHash _) = Nothing
signatureOnly (GuardScriptHash _) = Nothing

traverseScript
    :: Applicative f => (a -> f b) -> Script a -> f (Script b)
traverseScript f script = case script of
    RequireSignatureOf key -> RequireSignatureOf <$> f key
    RequireAllOf xs -> RequireAllOf <$> traverse (traverseScript f) xs
    RequireAnyOf xs -> RequireAnyOf <$> traverse (traverseScript f) xs
    RequireSomeOf n xs -> RequireSomeOf n <$> traverse (traverseScript f) xs
    ActiveFromSlot slot -> pure (ActiveFromSlot slot)
    ActiveUntilSlot slot -> pure (ActiveUntilSlot slot)

data AnyScript
    = NativeScript !(Script KeyHash) !ScriptReference
    | GuardedScript !(Script NativeRequirement) !ScriptReference
    | PlutusScript !PlutusScriptInfo !ScriptReference
    | AnyScriptReference !ScriptHash ![ReferenceInput]
    deriving (Eq, Generic, Show)
    deriving anyclass (NFData)

data TokenMapWithScripts = TokenMapWithScripts
    { txTokenMap :: !TokenMap
    , txScripts :: !(Map TokenPolicyId AnyScript)
    }
    deriving (Show, Generic, Eq)

emptyTokenMapWithScripts :: TokenMapWithScripts
emptyTokenMapWithScripts =
    TokenMapWithScripts
        { txTokenMap = mempty
        , txScripts = Map.empty
        }
