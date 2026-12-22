# Changelog

## 0.1.0.0 — 2026-12-18

* Initial release for GHC >= 10.0 (`0BSD`).
* Structural scanner and UTF-8 validator with 128-bit SIMD default, `-f-simd` (64-bit SWAR), and opt-in `-f+c-simd` (C intrinsics for decode).
* On-Demand cursor (`Data.Talos.OnDemand`) with streaming `Decoder`, `RawKey`, `skipValue`, container combinators, and max-depth limits.
* `FromJson`/`ToJson` typeclasses (`Data.Talos.Decode`, `Data.Talos.Encode`, `Data.Talos.Derive`) with `GHC.Generics` (`Generically`) and Template Haskell derivation across all five `SumEncoding`s, standard library instances, Ryu `Double` formatting, and SIMD string escaping.
* Path projections (`At`, `AtOpt`, `AtPath`, `AtIndex`), single-pass `ObjectQuery`, `Fold` aggregations, NDJSON streaming (`Data.Talos.Stream`), and effectful `DecoderT`/`ObjectQueryT`/`FoldM` (`Data.Talos.Trans`).
* `Fields`/`Elems` manual encoding builders with `QualifiedDo` (`Data.Talos.Encode.Do`), `JsonValue` AST (`Data.Talos.Value`), RFC 6901 JSON Pointer (`Data.Talos.Pointer`), `Data.Talos.Prelude`, and formatted error diagnostics (`Data.Talos.Diagnostic`).
