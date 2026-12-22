# Changelog

## 0.2.1.0 — 2026-12-22

* Added opt-in high-throughput NDJSON module `Data.Talos.Ndjson` with Stage-1 per-line document indexing (`NdjsonIndex`, `NdjsonWorkspace`, `indexNdjson`, `indexNdjsonWith`, `splitNdjsonChunks`) across the SIMD, SWAR, and `-f+c-simd` backends.
* Added early-exit filtering and projection (`NdjsonQuery`, `CompiledNdjsonQuery`, `MatchResult`, `whenFieldEq`, `whenPathEq`, `whenFieldWith`, `whenFieldPresent`, `matchField`, `matchPath`, `fromObjectQuery`, and `foldNdjsonQuery*` streaming folds) plus `runObjectQueryEarly` in `Data.Talos.Query`.
* Added zero-allocation raw-byte string comparison (`decodeStringEq`, `decodeStringEqUtf8`, `decodeStringEqShort` in `Data.Talos.OnDemand`, backed by `decodeStringEq#`).

## 0.2.0.0 — 2026-12-22

### Breaking
* `decodeStream`, `decodeStreamT`, `decodeManyStream`, `foldMany`, and `foldManyF` now take strict `ByteString` directly (use `*Padded` variants for pre-padded `PaddedBuffer`).
* `atField`, `atFieldT`, `foldField`, and `foldFieldM` now take `Text` keys (use `*Utf8` variants for pre-encoded UTF-8 `ByteString`).
* `decodeRawJson` now validates RFC 8259 syntax (`decodeRawJsonUnchecked` for lazy skipping; `mkRawJson` smart constructor).
* Added `InputTooLarge` to `ScanError` for inputs exceeding the ~4 GiB structural index limit.

### Fixes & Improvements
* Extracted shared SIMD/SWAR/bit-parallel, UTF-8, Ryu, Eisel-Lemire, and `PaddedBuffer` internals into `talos-simd` (upgrading `Double` parsing to Eisel-Lemire for up to 19-digit mantissas).
* Fixed `< 4`-token block UB and `0xFF` lookup-table bug in the scanner / `-f+c-simd`, and worked around GHC 10 `-g2` build failures on `shuffleWord8X16#`.
* Hardened `skipValue`, escaped skipped keys, `ObjectQuery`/`ObjectQueryT`, `MaxDepthExceeded` reporting, `rejectDuplicateKeys` on tagged sums, TH deriving (phantom/HKD types & tag-collision checks), and `camelToSnake` acronyms.
* Preserved `-0.0` in `Double`, added exact binary32 `decodeFloat32` (`FromJson Float`), exact decimal encoding for `Fixed`/`NominalDiffTime`/`DiffTime`, RFC 3339 timezone offsets in `FromJsonKey UTCTime`, and O(N) huge-exponent handling in `decodeScientific`.
* Fixed O(N²) carry concatenation and zero-consuming decoder loops in `Data.Talos.Stream`, added `feedNdjsonChunkBounded` and direct batch folding in `foldNdjsonSource`, and optimized `prettyFormatJson` and `readPaddedFile`.
* Added `decodeTextCopy` (avoids pinning large/NDJSON buffers), `MonadFail` for `Decoder`/`DecoderT`, `NFData` instances across public types, `InvalidUtf8` offset diagnostics, `DecoderT` parity helpers, and Haddock doctests.

## 0.1.0.0 — 2026-12-18

* Initial release for GHC >= 10.0 (`0BSD`).
* Structural scanner and UTF-8 validator with 128-bit SIMD default, `-f-simd` (64-bit SWAR), and opt-in `-f+c-simd` (C intrinsics for decode).
* On-Demand cursor (`Data.Talos.OnDemand`) with streaming `Decoder`, `RawKey`, `skipValue`, container combinators, and max-depth limits.
* `FromJson`/`ToJson` typeclasses (`Data.Talos.Decode`, `Data.Talos.Encode`, `Data.Talos.Derive`) with `GHC.Generics` (`Generically`) and Template Haskell derivation across all five `SumEncoding`s, standard library instances, Ryu `Double` formatting, and SIMD string escaping.
* Path projections (`At`, `AtOpt`, `AtPath`, `AtIndex`), single-pass `ObjectQuery`, `Fold` aggregations, NDJSON streaming (`Data.Talos.Stream`), and effectful `DecoderT`/`ObjectQueryT`/`FoldM` (`Data.Talos.Trans`).
* `Fields`/`Elems` manual encoding builders with `QualifiedDo` (`Data.Talos.Encode.Do`), `JsonValue` AST (`Data.Talos.Value`), RFC 6901 JSON Pointer (`Data.Talos.Pointer`), `Data.Talos.Prelude`, and formatted error diagnostics (`Data.Talos.Diagnostic`).
