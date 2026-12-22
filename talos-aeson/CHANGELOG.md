# Changelog

## 0.2.0.0 — 2026-12-22

* Updated for `talos >= 0.2 && < 0.3`.
* Fixed `ViaTalos` `toJSON` on deeply nested values and `parseJSON` on large `Integer` / `Natural` values (`>= 10^20`).

## 0.1.0.0 — 2026-12-18

* Initial release of `talos-aeson` (`0BSD`): `ViaAeson` / `ViaTalos` adapters, `toAesonEncoding` / `fromAesonEncoding`, `decodeAesonValue` / `encodeAesonValue` / `eitherDecodeAeson*`, and `jsonValueToAeson` / `aesonToJsonValue`.
