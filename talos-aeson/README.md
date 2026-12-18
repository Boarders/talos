# talos-aeson

Zero-orphan interoperability bridge between [`talos`](https://hackage.haskell.org/package/talos) and [`aeson`](https://hackage.haskell.org/package/aeson).

## QuickStart

```haskell
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}

import qualified Data.Aeson as Aeson
import Data.Int (Int64)
import Data.Talos (FromJson, ToJson)
import Data.Talos.Aeson (ViaAeson(..), ViaTalos(..), eitherDecodeAeson)
import Data.Text (Text)
import GHC.Generics (Generic, Generically(..))

-- 1. Accelerate an aeson type (e.g. for servant / yesod) using talos:
data User = User { userId :: !Int64, name :: !Text }
  deriving stock (Show, Eq, Generic)
  deriving (FromJson, ToJson)             via (Generically User)
  deriving (Aeson.FromJSON, Aeson.ToJSON) via (ViaTalos User)

-- 2. Reuse an existing aeson-only type inside talos records:
newtype LegacyId = LegacyId Text
  deriving newtype (Show, Eq, Aeson.FromJSON, Aeson.ToJSON)
  deriving (FromJson, ToJson) via (ViaAeson LegacyId)

-- 3. Decode any Aeson.FromJSON type using talos's SIMD scanner:
-- eitherDecodeAeson @User jsonBytes :: Either String User
```

Also exports O(1) `Encoding` bridges (`toAesonEncoding`, `fromAesonEncoding`), direct SIMD `Aeson.Value` decoding (`decodeAesonValue`, `eitherDecodeAesonDetailed`, `eitherDecodeAesonWith`), and lossless `jsonValueToAeson` / `aesonToJsonValue`.

See [github.com/boarders/talos](https://github.com/boarders/talos) for full documentation and benchmarks.
