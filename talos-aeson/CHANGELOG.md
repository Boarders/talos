# Changelog

## 0.1.0.0 — Unreleased

* Initial release of `talos-aeson` (`0BSD` license):
  * Zero-orphan `DerivingVia` adapters (`ViaAeson`, `ViaTalos`).
  * O(1) zero-copy `toAesonEncoding` / `fromAesonEncoding` bridges.
  * Direct 128-bit SIMD On-Demand `Aeson.Value` decoder (`decodeAesonValue`, `eitherDecodeAeson`, `eitherDecodeAesonDetailed`, `eitherDecodeAesonWith`) and `encodeAesonValue`.
  * Lossless `Scientific`-backed `jsonValueToAeson` / `aesonToJsonValue` conversions.
