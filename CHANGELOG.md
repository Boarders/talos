# Changelog

## 0.1.0.0 — Unreleased

* Initial release of `talos`, a pure Haskell, zero-FFI, zero-`-XCPP` SIMD JSON parser and encoder targeting GHC >= 10.0 (`0BSD` license).
* **SIMD structural scan & backends**: 128-bit pure-Haskell SIMD structural indexer + RFC 3629 UTF-8 validator by default, with `-f-simd` (64-bit SWAR fallback for GHCi bytecode / HLS) and opt-in `-f+c-simd` (C intrinsics for `TBL`/`PSHUFB`, `CMEQ`/`PCMPEQB`, `ADDP`/`PMOVMSKB`, and full-SIMD UTF-8 until GHC exposes those primops).
* **Layer 1 On-Demand cursor (`Data.Talos.OnDemand`)**: unboxed streaming `Decoder`, `RawKey`, `skipValue`, `withObject`, `withObjectScoped`, `withArrayFold`, `runArraySeq`, `atField`, `atIndex`, and universal register-threaded max-depth protection.
* **Layer 2 Serde-style deriving (`Data.Talos.Decode`, `Data.Talos.Encode`, `Data.Talos.Derive`)**:
  * Full `GHC.Generics` (`deriving via (Generically a)`) and Template Haskell (`deriveFromJson`, `deriveToJson`, `deriveJson`) across all 5 `SumEncoding` strategies (Serde-style `ExternallyTagged` default), 2-level PATCH `Maybe (Maybe a)`, arbitrary-depth `TaggedMaybe`, and configurable `rejectUnknownFields` / `rejectDuplicateKeys`.
  * Complete standard library instances (`base`, `text`, `containers`, `unordered-containers`, `vector`, `time`, `scientific`, `Version`, `Semigroup` wrappers).
  * Pure-Haskell, zero-FFI, zero-allocation Ryu (`d2s`) `Double` formatter + 128-bit SIMD UTF-8 string escaping.
* **Declarative extraction & streaming folds (`Data.Talos.Query`, `Data.Talos.Fold`)**:
  * Type-level zero-cost path projections (`At`, `AtOpt`, `AtPath`, `AtIndex`).
  * Applicative single-pass `ObjectQuery` compiling shared nested paths into a merged prefix trie with scoped per-object in-place slot storage.
  * Zero-dependency `foldl`-style `Applicative` `Fold` fused directly into `foldArray`, `foldField`, `foldPointer`, `foldManyF`, `foldNdjsonSourceF`, `foldNdjsonHandleF`, and `foldNdjsonFileF`.
* **Effectful decoding (`Data.Talos.Trans`)**:
  * Zero-overhead-to-pure CPS monad transformer `DecoderT m a` (`MonadTrans`, `MonadIO`, `liftDecoder`), multi-shot-safe `ObjectQueryT`, and effectful streaming `FoldM m a b`.
* **Manual encoding DSL & Prelude (`Data.Talos.Encode.Do`, `Data.Talos.Prelude`)**:
  * Comma-interspersing `Fields` (objects) and `Elems` (arrays) monoids with zero-overhead `-XQualifiedDo` syntax (`J.object J.do`, `J.array J.do`).
  * Batteries-included `Data.Talos.Prelude` with strict/lazy `ByteString`, `Text`, `FilePath`, `Handle`, pretty-printing (`encodePretty`), NDJSON encoding (`encodeMany`, `encodeNdjsonFile`), and transport-agnostic `decodeSource` / `foldNdjsonSourceF` / `encodeToSink` helpers for sockets, TLS, and HTTP bodies.
* **Lossless dynamic AST & RFC 6901 Pointer (`Data.Talos.Value`, `Data.Talos.Pointer`)**: arbitrary-precision `Scientific`-backed `JsonValue` and streaming `atPointer` / `atPointerText`.
* **Cold diagnostics & zero-cost error paths (`Data.Talos.Error`, `Data.Talos.Diagnostic`)**: `Exception JsonError`, cold-branch-only JSONPath breadcrumbs (`InPath`, `PathSegment`, `formatPath`), and `diagnose`-style windowed error rendering (`locateJsonError`, `formatJsonError`, `formatJsonErrorWith`).
