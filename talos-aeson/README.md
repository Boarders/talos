# talos-aeson

Zero-orphan interoperability bridge between [`talos`](https://hackage.haskell.org/package/talos) (pure-Haskell GHC 10 SIMD JSON parser & encoder) and [`aeson`](https://hackage.haskell.org/package/aeson).

## Highlights

- **Use existing `aeson` types inside `talos` records** via `deriving (FromJson, ToJson) via (ViaAeson a)`:
  - Decoding runs through `talos`'s SIMD On-Demand cursor straight into `Aeson.Value` (skipping `attoparsec`, enforcing universal max-depth protection).
  - Encoding wraps `Aeson.toEncoding` in O(1) with zero intermediate `ByteString` copy.
- **Accelerate existing `aeson` / `servant` / `yesod` services** via `deriving (Aeson.FromJSON, Aeson.ToJSON) via (ViaTalos a)` or `toAesonEncoding . Talos.toEncoding` — O(1) zero-copy bridge into `Aeson.Encoding` powered by `talos`'s 128-bit SIMD string escaper and zero-alloc Ryu `Double` formatter.
- **SIMD-accelerated `Aeson.Value` decoding**: `decodeAesonValue`, `eitherDecodeAeson`, `eitherDecodeAesonDetailed`, and reusable-parser `eitherDecodeAesonWith`.
- **Zero orphan instances**: all `FromJson` / `ToJson` / `FromJSON` / `ToJSON` instances live on the `ViaAeson` and `ViaTalos` newtypes.
