/*
 * talos_simd.c — Optional decode-only C SIMD intrinsics backend for `talos` (-f+c-simd).
 *
 * Implements the structural scan + RFC 3629 UTF-8 validation kernel using
 * hardware SIMD instructions that GHC 10.0 does not yet expose as native primops:
 *   - Vector byte table-lookup (ARM64 TBL/TBX, x86_64 PSHUFB)
 *   - Vector byte equality / comparison (ARM64 CMEQ/CMLT, x86_64 PCMPEQB)
 *   - Pairwise add / movemask (ARM64 ADDP, x86_64 PMOVMSKB)
 *   - Saturating sub & vector byte shifts for full-SIMD RFC 3629 UTF-8 validation
 *   - Hardware POPCNT / CLZ / PCLMULQDQ
 *
 * Only compiled when the user explicitly opts in via Cabal flag `-f+c-simd`.
 * Encoding always stays pure Haskell (GHC 10's inline Word8X16# loop beats
 * per-string FFI calls by 5-8%). Out of the box, `talos` is 100% pure Haskell.
 *
 * License: 0BSD (matches talos).
 */

#include <stddef.h>
#include <stdint.h>

#if defined(__aarch64__)
#  include <arm_neon.h>
#elif defined(__x86_64__)
#  include <immintrin.h>
#endif

/* ============================================================================
 * Shared scalar bit-parallel helpers (64-bit structural step & bit extraction)
 * ============================================================================ */

static inline uint64_t talos_prefix_xor_scalar(uint64_t x) {
  x ^= x << 1;
  x ^= x << 2;
  x ^= x << 4;
  x ^= x << 8;
  x ^= x << 16;
  x ^= x << 32;
  return x;
}

static inline uint64_t talos_escape_step(uint64_t bs_mask, uint64_t *next_is_esc) {
  if (bs_mask == 0ULL) {
    uint64_t esc = *next_is_esc;
    *next_is_esc = 0ULL;
    return esc;
  }
  const uint64_t odd_bits    = 0xAAAAAAAAAAAAAAAAULL;
  uint64_t pot_esc           = bs_mask & ~(*next_is_esc);
  uint64_t maybe_esc         = pot_esc << 1;
  uint64_t esc_and_term      = ((maybe_esc | odd_bits) - pot_esc) ^ odd_bits;
  uint64_t escaped           = esc_and_term ^ (bs_mask | *next_is_esc);
  uint64_t escape_ch         = esc_and_term & bs_mask;
  *next_is_esc               = escape_ch >> 63;
  return escaped;
}

static inline uint64_t talos_structural_step(
    uint64_t bs_mask,
    uint64_t qt_raw,
    uint64_t op_mask,
    uint64_t ws_mask,
    uint64_t ctrl_mask,
    uint64_t *next_is_esc,
    uint64_t *prev_outside,
    uint64_t *prev_scalar_end,
    uint64_t *unesc_err,
    uint64_t (*prefix_xor_fn)(uint64_t)) {
  uint64_t escaped          = talos_escape_step(bs_mask, next_is_esc);
  uint64_t quote            = qt_raw & ~escaped;
  uint64_t outside_string   = prefix_xor_fn(quote) ^ (*prev_outside);
  *prev_outside             = (uint64_t)((int64_t)outside_string >> 63);
  uint64_t not_string_tail  = outside_string ^ quote;
  *unesc_err               |= ctrl_mask & ~outside_string;
  uint64_t scalar_end       = op_mask | ws_mask | quote;
  uint64_t follows_sc_end   = (scalar_end << 1) | (*prev_scalar_end);
  *prev_scalar_end          = scalar_end >> 63;
  uint64_t potential_struct = op_mask | (follows_sc_end & ~ws_mask);
  return potential_struct & not_string_tail;
}

static inline int64_t talos_write_bit_indexes(
    uint32_t *dst,
    int64_t out_idx,
    uint32_t base,
    uint64_t bits) {
  if (bits == 0ULL) return out_idx;
  int64_t cnt = (int64_t)__builtin_popcountll(bits);
  uint64_t b = bits;
  int64_t i = out_idx;
  /* Only run the 4-way unrolled path when at least 4 bits are set so
   * __builtin_ctzll(0) (undefined behavior) can never be invoked. */
  if (cnt >= 4) {
    dst[i + 0] = base + (uint32_t)__builtin_ctzll(b); b &= b - 1;
    dst[i + 1] = base + (uint32_t)__builtin_ctzll(b); b &= b - 1;
    dst[i + 2] = base + (uint32_t)__builtin_ctzll(b); b &= b - 1;
    dst[i + 3] = base + (uint32_t)__builtin_ctzll(b); b &= b - 1;
    i += 4;
  }
  while (b != 0ULL) {
    dst[i++] = base + (uint32_t)__builtin_ctzll(b);
    b &= b - 1;
  }
  return out_idx + cnt;
}

static inline int64_t talos_record_ndjson_starts(
    uint32_t *doc_starts,
    int64_t doc_idx,
    int64_t out_idx,
    uint64_t structurals,
    uint64_t nl_mask,
    int *waiting_ptr) {
  int waiting = *waiting_ptr;
  if (!waiting && nl_mask == 0ULL) {
    return doc_idx;
  }
  if (waiting && nl_mask == 0ULL) {
    if (structurals != 0ULL) {
      doc_starts[doc_idx++] = (uint32_t)out_idx;
      *waiting_ptr = 0;
    }
    return doc_idx;
  }
  uint64_t rem_s = structurals;
  uint64_t rem_nl = nl_mask;
  int64_t tok_cur = out_idx;
  for (;;) {
    if (waiting) {
      if (rem_s == 0ULL) {
        *waiting_ptr = 1;
        return doc_idx;
      }
      doc_starts[doc_idx++] = (uint32_t)tok_cur;
      uint64_t s_bit = rem_s & (0ULL - rem_s);
      uint64_t after_s = ~(s_bit | (s_bit - 1ULL));
      rem_nl &= after_s;
      waiting = 0;
      if (rem_nl == 0ULL) {
        *waiting_ptr = 0;
        return doc_idx;
      }
    } else {
      if (rem_nl == 0ULL) {
        *waiting_ptr = 0;
        return doc_idx;
      }
      uint64_t n_bit = rem_nl & (0ULL - rem_nl);
      uint64_t before_n = n_bit - 1ULL;
      uint64_t after_n = ~(n_bit | before_n);
      tok_cur += (int64_t)__builtin_popcountll(rem_s & before_n);
      rem_s &= after_n;
      rem_nl &= after_n;
      waiting = 1;
    }
  }
}

/* ============================================================================
 * UTF-8 lookup4 table constants (RFC 3629, simdjson algorithm)
 * ============================================================================ */

#define U8_TOO_SHORT      (1u << 0)
#define U8_TOO_LONG       (1u << 1)
#define U8_OVERLONG_3     (1u << 2)
#define U8_TOO_LARGE      (1u << 3)
#define U8_SURROGATE      (1u << 4)
#define U8_OVERLONG_2     (1u << 5)
#define U8_TOO_LARGE_1000 (1u << 6)
#define U8_OVERLONG_4     (1u << 6)
#define U8_TWO_CONTS      (1u << 7)
#define U8_CARRY          (U8_TOO_SHORT | U8_TOO_LONG | U8_TWO_CONTS)

static const uint8_t TALOS_UTF8_BYTE1_HIGH[16] = {
  U8_TOO_LONG, U8_TOO_LONG, U8_TOO_LONG, U8_TOO_LONG,
  U8_TOO_LONG, U8_TOO_LONG, U8_TOO_LONG, U8_TOO_LONG,
  U8_TWO_CONTS, U8_TWO_CONTS, U8_TWO_CONTS, U8_TWO_CONTS,
  U8_TOO_SHORT | U8_OVERLONG_2,
  U8_TOO_SHORT,
  U8_TOO_SHORT | U8_OVERLONG_3 | U8_SURROGATE,
  U8_TOO_SHORT | U8_TOO_LARGE | U8_TOO_LARGE_1000 | U8_OVERLONG_4
};

static const uint8_t TALOS_UTF8_BYTE1_LOW[16] = {
  U8_CARRY | U8_OVERLONG_3 | U8_OVERLONG_2 | U8_OVERLONG_4,
  U8_CARRY | U8_OVERLONG_2,
  U8_CARRY,
  U8_CARRY,
  U8_CARRY | U8_TOO_LARGE,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000 | U8_SURROGATE,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000,
  U8_CARRY | U8_TOO_LARGE | U8_TOO_LARGE_1000
};

static const uint8_t TALOS_UTF8_BYTE2_HIGH[16] = {
  U8_TOO_SHORT, U8_TOO_SHORT, U8_TOO_SHORT, U8_TOO_SHORT,
  U8_TOO_SHORT, U8_TOO_SHORT, U8_TOO_SHORT, U8_TOO_SHORT,
  U8_TOO_LONG | U8_OVERLONG_2 | U8_TWO_CONTS | U8_OVERLONG_3 | U8_TOO_LARGE_1000 | U8_OVERLONG_4,
  U8_TOO_LONG | U8_OVERLONG_2 | U8_TWO_CONTS | U8_OVERLONG_3 | U8_TOO_LARGE,
  U8_TOO_LONG | U8_OVERLONG_2 | U8_TWO_CONTS | U8_SURROGATE  | U8_TOO_LARGE,
  U8_TOO_LONG | U8_OVERLONG_2 | U8_TWO_CONTS | U8_SURROGATE  | U8_TOO_LARGE,
  U8_TOO_SHORT, U8_TOO_SHORT, U8_TOO_SHORT, U8_TOO_SHORT
};

static const uint8_t TALOS_UTF8_MAX_INCOMPLETE_16[16] = {
  0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
  0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xEF, 0xDF, 0xBF
};

/* ============================================================================
 * ARM64 NEON implementation
 * ============================================================================ */

#if defined(__aarch64__)

static inline uint8x16_t neon_reduce4(
    uint8x16_t bit_mask,
    uint8x16_t m0, uint8x16_t m1, uint8x16_t m2, uint8x16_t m3) {
  uint8x16_t b0 = vandq_u8(m0, bit_mask);
  uint8x16_t b1 = vandq_u8(m1, bit_mask);
  uint8x16_t b2 = vandq_u8(m2, bit_mask);
  uint8x16_t b3 = vandq_u8(m3, bit_mask);
  uint8x16_t s0 = vpaddq_u8(b0, b1);
  uint8x16_t s1 = vpaddq_u8(b2, b3);
  return vpaddq_u8(s0, s1);
}

static inline uint8x16_t neon_utf8_check_chunk(
    uint8x16_t input,
    uint8x16_t prev,
    uint8x16_t t_b1h,
    uint8x16_t t_b1l,
    uint8x16_t t_b2h) {
  uint8x16_t prev1 = vextq_u8(prev, input, 15);
  uint8x16_t prev2 = vextq_u8(prev, input, 14);
  uint8x16_t prev3 = vextq_u8(prev, input, 13);

  uint8x16_t b1h = vqtbl1q_u8(t_b1h, vshrq_n_u8(prev1, 4));
  uint8x16_t b1l = vqtbl1q_u8(t_b1l, vandq_u8(prev1, vdupq_n_u8(0x0F)));
  uint8x16_t b2h = vqtbl1q_u8(t_b2h, vshrq_n_u8(input, 4));
  uint8x16_t sc  = vandq_u8(vandq_u8(b1h, b1l), b2h);

  uint8x16_t is3 = vqsubq_u8(prev2, vdupq_n_u8(0xE0 - 0x80));
  uint8x16_t is4 = vqsubq_u8(prev3, vdupq_n_u8(0xF0 - 0x80));
  uint8x16_t must23_80 = vandq_u8(vorrq_u8(is3, is4), vdupq_n_u8(0x80));
  return veorq_u8(must23_80, sc);
}

int64_t talos_scan_simd(const uint8_t *src, int64_t padded_len, uint32_t *dst) {
  if (padded_len < 0 || padded_len > 0xFFFF0000LL) return -5;
  static const uint8_t op_tbl_bytes[16] = {
    0x10, 0, ',', ':', 0, '[', ']', '{', '}', 0, 0, 0, 0, 0, 0, 0
  };
  static const uint8_t ws_tbl_bytes[16] = {
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0xFF, 0xFF, 0, 0, 0xFF, 0, 0
  };
  static const uint8_t bit_mask_bytes[16] = {
    0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80,
    0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80
  };

  const uint8x16_t op_table   = vld1q_u8(op_tbl_bytes);
  const uint8x16_t ws_table   = vld1q_u8(ws_tbl_bytes);
  const uint8x16_t bit_mask   = vld1q_u8(bit_mask_bytes);
  const uint8x16_t v_three    = vdupq_n_u8(3);
  const uint8x16_t v_space    = vdupq_n_u8(' ');
  const uint8x16_t v_quote    = vdupq_n_u8('"');
  const uint8x16_t v_slash    = vdupq_n_u8('\\');
  const uint8x16_t v_ctrl_lim = vdupq_n_u8(0x20);
  const uint8x16_t v_zero     = vdupq_n_u8(0);

  const uint8x16_t t_b1h      = vld1q_u8(TALOS_UTF8_BYTE1_HIGH);
  const uint8x16_t t_b1l      = vld1q_u8(TALOS_UTF8_BYTE1_LOW);
  const uint8x16_t t_b2h      = vld1q_u8(TALOS_UTF8_BYTE2_HIGH);
  const uint8x16_t v_max_inc  = vld1q_u8(TALOS_UTF8_MAX_INCOMPLETE_16);

  uint8x16_t utf8_err        = v_zero;
  uint8x16_t prev_input      = v_zero;
  uint8x16_t prev_incomplete = v_zero;

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int64_t  out_idx         = 0;

  for (int64_t off = 0; off < padded_len; off += 64) {
    uint8x16_t c0 = vld1q_u8(src + off + 0);
    uint8x16_t c1 = vld1q_u8(src + off + 16);
    uint8x16_t c2 = vld1q_u8(src + off + 32);
    uint8x16_t c3 = vld1q_u8(src + off + 48);

    /* Backslash & Quote masks via single-instruction CMEQ + ADDP */
    uint8x16_t q_bs = neon_reduce4(bit_mask,
      vceqq_u8(c0, v_slash), vceqq_u8(c1, v_slash),
      vceqq_u8(c2, v_slash), vceqq_u8(c3, v_slash));
    uint8x16_t q_qt = neon_reduce4(bit_mask,
      vceqq_u8(c0, v_quote), vceqq_u8(c1, v_quote),
      vceqq_u8(c2, v_quote), vceqq_u8(c3, v_quote));
    uint64x2_t pair_bq = vreinterpretq_u64_u8(vpaddq_u8(q_bs, q_qt));
    uint64_t bs_mask = vgetq_lane_u64(pair_bq, 0);
    uint64_t qt_raw  = vgetq_lane_u64(pair_bq, 1);

    /* Structural operators via TBL + CMEQ */
    uint8x16_t op0 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c0, v_three), 4)), c0);
    uint8x16_t op1 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c1, v_three), 4)), c1);
    uint8x16_t op2 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c2, v_three), 4)), c2);
    uint8x16_t op3 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c3, v_three), 4)), c3);
    uint8x16_t q_op = neon_reduce4(bit_mask, op0, op1, op2, op3);

    /* Whitespace via CMEQ(' ') + TBX */
    uint8x16_t ws0 = vqtbx1q_u8(vceqq_u8(c0, v_space), ws_table, c0);
    uint8x16_t ws1 = vqtbx1q_u8(vceqq_u8(c1, v_space), ws_table, c1);
    uint8x16_t ws2 = vqtbx1q_u8(vceqq_u8(c2, v_space), ws_table, c2);
    uint8x16_t ws3 = vqtbx1q_u8(vceqq_u8(c3, v_space), ws_table, c3);
    uint8x16_t q_ws = neon_reduce4(bit_mask, ws0, ws1, ws2, ws3);

    uint64x2_t pair_ow = vreinterpretq_u64_u8(vpaddq_u8(q_op, q_ws));
    uint64_t op_mask = vgetq_lane_u64(pair_ow, 0);
    uint64_t ws_mask = vgetq_lane_u64(pair_ow, 1);

    /* Control chars (< 0x20) via single-instruction CMLT/CMHI */
    uint8x16_t q_ctrl = neon_reduce4(bit_mask,
      vcltq_u8(c0, v_ctrl_lim), vcltq_u8(c1, v_ctrl_lim),
      vcltq_u8(c2, v_ctrl_lim), vcltq_u8(c3, v_ctrl_lim));
    uint64_t ctrl_mask = vgetq_lane_u64(vreinterpretq_u64_u8(vpaddq_u8(q_ctrl, q_ctrl)), 0);

    /* Full-SIMD RFC 3629 UTF-8 validation with ASCII fast path */
    uint8x16_t or_all = vorrq_u8(vorrq_u8(c0, c1), vorrq_u8(c2, c3));
    if (vmaxvq_u8(or_all) < 0x80) {
      utf8_err        = vorrq_u8(utf8_err, prev_incomplete);
      prev_input      = c3;
      prev_incomplete = v_zero;
    } else {
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c0, prev_input, t_b1h, t_b1l, t_b2h));
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c1, c0,         t_b1h, t_b1l, t_b2h));
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c2, c1,         t_b1h, t_b1l, t_b2h));
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c3, c2,         t_b1h, t_b1l, t_b2h));
      prev_incomplete = vcgtq_u8(c3, v_max_inc);
      prev_input      = c3;
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);

    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  /* Final EOF UTF-8 incomplete check */
  utf8_err = vorrq_u8(utf8_err, prev_incomplete);

  if (~prev_outside != 0ULL)      return -1; /* UnclosedString */
  if (unesc_err != 0ULL)          return -2; /* UnescapedControlChar */
  if (vmaxvq_u8(utf8_err) != 0)   return -3; /* InvalidUtf8 */
  if (out_idx == 0)               return -4; /* EmptyInput */
  return out_idx;
}

int64_t talos_scan_ndjson_simd(
    const uint8_t *src,
    int64_t padded_len,
    uint32_t *dst,
    uint32_t *doc_starts,
    int64_t doc_cap,
    int64_t *doc_count_out) {
  if (padded_len < 0 || padded_len > 0xFFFF0000LL) return -5;
  static const uint8_t op_tbl_bytes[16] = {
    0x10, 0, ',', ':', 0, '[', ']', '{', '}', 0, 0, 0, 0, 0, 0, 0
  };
  static const uint8_t ws_tbl_bytes[16] = {
    0, 0, 0, 0, 0, 0, 0, 0, 0, 0xFF, 0xFF, 0, 0, 0xFF, 0, 0
  };
  static const uint8_t bit_mask_bytes[16] = {
    0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80,
    0x01, 0x02, 0x04, 0x08, 0x10, 0x20, 0x40, 0x80
  };

  const uint8x16_t op_table   = vld1q_u8(op_tbl_bytes);
  const uint8x16_t ws_table   = vld1q_u8(ws_tbl_bytes);
  const uint8x16_t bit_mask   = vld1q_u8(bit_mask_bytes);
  const uint8x16_t v_three    = vdupq_n_u8(3);
  const uint8x16_t v_space    = vdupq_n_u8(' ');
  const uint8x16_t v_nl       = vdupq_n_u8('\n');
  const uint8x16_t v_quote    = vdupq_n_u8('"');
  const uint8x16_t v_slash    = vdupq_n_u8('\\');
  const uint8x16_t v_ctrl_lim = vdupq_n_u8(0x20);
  const uint8x16_t v_zero     = vdupq_n_u8(0);

  const uint8x16_t t_b1h      = vld1q_u8(TALOS_UTF8_BYTE1_HIGH);
  const uint8x16_t t_b1l      = vld1q_u8(TALOS_UTF8_BYTE1_LOW);
  const uint8x16_t t_b2h      = vld1q_u8(TALOS_UTF8_BYTE2_HIGH);
  const uint8x16_t v_max_inc  = vld1q_u8(TALOS_UTF8_MAX_INCOMPLETE_16);

  uint8x16_t utf8_err        = v_zero;
  uint8x16_t prev_input      = v_zero;
  uint8x16_t prev_incomplete = v_zero;

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int64_t  out_idx         = 0;
  int64_t  doc_idx         = 0;
  int      waiting         = 1;

  for (int64_t off = 0; off < padded_len; off += 64) {
    uint8x16_t c0 = vld1q_u8(src + off + 0);
    uint8x16_t c1 = vld1q_u8(src + off + 16);
    uint8x16_t c2 = vld1q_u8(src + off + 32);
    uint8x16_t c3 = vld1q_u8(src + off + 48);

    uint8x16_t q_bs = neon_reduce4(bit_mask,
      vceqq_u8(c0, v_slash), vceqq_u8(c1, v_slash),
      vceqq_u8(c2, v_slash), vceqq_u8(c3, v_slash));
    uint8x16_t q_qt = neon_reduce4(bit_mask,
      vceqq_u8(c0, v_quote), vceqq_u8(c1, v_quote),
      vceqq_u8(c2, v_quote), vceqq_u8(c3, v_quote));
    uint64x2_t pair_bq = vreinterpretq_u64_u8(vpaddq_u8(q_bs, q_qt));
    uint64_t bs_mask = vgetq_lane_u64(pair_bq, 0);
    uint64_t qt_raw  = vgetq_lane_u64(pair_bq, 1);

    uint8x16_t op0 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c0, v_three), 4)), c0);
    uint8x16_t op1 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c1, v_three), 4)), c1);
    uint8x16_t op2 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c2, v_three), 4)), c2);
    uint8x16_t op3 = vceqq_u8(vqtbl1q_u8(op_table, vshrq_n_u8(vaddq_u8(c3, v_three), 4)), c3);
    uint8x16_t q_op = neon_reduce4(bit_mask, op0, op1, op2, op3);

    uint8x16_t ws0 = vqtbx1q_u8(vceqq_u8(c0, v_space), ws_table, c0);
    uint8x16_t ws1 = vqtbx1q_u8(vceqq_u8(c1, v_space), ws_table, c1);
    uint8x16_t ws2 = vqtbx1q_u8(vceqq_u8(c2, v_space), ws_table, c2);
    uint8x16_t ws3 = vqtbx1q_u8(vceqq_u8(c3, v_space), ws_table, c3);
    uint8x16_t q_ws = neon_reduce4(bit_mask, ws0, ws1, ws2, ws3);

    uint64x2_t pair_ow = vreinterpretq_u64_u8(vpaddq_u8(q_op, q_ws));
    uint64_t op_mask = vgetq_lane_u64(pair_ow, 0);
    uint64_t ws_mask = vgetq_lane_u64(pair_ow, 1);

    uint8x16_t q_ctrl = neon_reduce4(bit_mask,
      vcltq_u8(c0, v_ctrl_lim), vcltq_u8(c1, v_ctrl_lim),
      vcltq_u8(c2, v_ctrl_lim), vcltq_u8(c3, v_ctrl_lim));
    uint8x16_t q_nl = neon_reduce4(bit_mask,
      vceqq_u8(c0, v_nl), vceqq_u8(c1, v_nl),
      vceqq_u8(c2, v_nl), vceqq_u8(c3, v_nl));
    uint64x2_t pair_cn = vreinterpretq_u64_u8(vpaddq_u8(q_ctrl, q_nl));
    uint64_t ctrl_mask = vgetq_lane_u64(pair_cn, 0);
    uint64_t nl_mask   = vgetq_lane_u64(pair_cn, 1);

    uint8x16_t or_all = vorrq_u8(vorrq_u8(c0, c1), vorrq_u8(c2, c3));
    if (vmaxvq_u8(or_all) < 0x80) {
      utf8_err        = vorrq_u8(utf8_err, prev_incomplete);
      prev_input      = c3;
      prev_incomplete = v_zero;
    } else {
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c0, prev_input, t_b1h, t_b1l, t_b2h));
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c1, c0,         t_b1h, t_b1l, t_b2h));
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c2, c1,         t_b1h, t_b1l, t_b2h));
      utf8_err = vorrq_u8(utf8_err, neon_utf8_check_chunk(c3, c2,         t_b1h, t_b1l, t_b2h));
      prev_incomplete = vcgtq_u8(c3, v_max_inc);
      prev_input      = c3;
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);

    if (waiting || nl_mask != 0ULL) {
      if (__builtin_expect(doc_idx + 34 >= doc_cap, 0)) return -6;
      doc_idx = talos_record_ndjson_starts(doc_starts, doc_idx, out_idx, structurals, nl_mask, &waiting);
    }
    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  utf8_err = vorrq_u8(utf8_err, prev_incomplete);

  if (~prev_outside != 0ULL)      return -1;
  if (unesc_err != 0ULL)          return -2;
  if (vmaxvq_u8(utf8_err) != 0)   return -3;
  if (out_idx == 0)               return -4;
  doc_starts[doc_idx] = (uint32_t)out_idx;
  *doc_count_out = doc_idx;
  return out_idx;
}

/* ============================================================================
 * x86_64 implementation (runtime-dispatched SSSE3/PCLMUL/POPCNT + SSE2 fallback)
 * ============================================================================ */

#elif defined(__x86_64__)

static inline __m128i sse_utf8_check_chunk_ssse3(
    __m128i input,
    __m128i prev,
    __m128i t_b1h,
    __m128i t_b1l,
    __m128i t_b2h) __attribute__((target("ssse3")));

static inline __m128i sse_utf8_check_chunk_ssse3(
    __m128i input,
    __m128i prev,
    __m128i t_b1h,
    __m128i t_b1l,
    __m128i t_b2h) {
  __m128i prev1 = _mm_alignr_epi8(input, prev, 15);
  __m128i prev2 = _mm_alignr_epi8(input, prev, 14);
  __m128i prev3 = _mm_alignr_epi8(input, prev, 13);

  __m128i v_0f  = _mm_set1_epi8(0x0F);
  __m128i b1h   = _mm_shuffle_epi8(t_b1h, _mm_and_si128(_mm_srli_epi16(prev1, 4), v_0f));
  __m128i b1l   = _mm_shuffle_epi8(t_b1l, _mm_and_si128(prev1, v_0f));
  __m128i b2h   = _mm_shuffle_epi8(t_b2h, _mm_and_si128(_mm_srli_epi16(input, 4), v_0f));
  __m128i sc    = _mm_and_si128(_mm_and_si128(b1h, b1l), b2h);

  __m128i is3   = _mm_subs_epu8(prev2, _mm_set1_epi8((char)(0xE0 - 0x80)));
  __m128i is4   = _mm_subs_epu8(prev3, _mm_set1_epi8((char)(0xF0 - 0x80)));
  __m128i must23_80 = _mm_and_si128(_mm_or_si128(is3, is4), _mm_set1_epi8((char)0x80));
  return _mm_xor_si128(must23_80, sc);
}

static inline uint64_t x86_movemask4(__m128i m0, __m128i m1, __m128i m2, __m128i m3) {
  uint64_t b0 = (uint64_t)(uint32_t)_mm_movemask_epi8(m0);
  uint64_t b1 = (uint64_t)(uint32_t)_mm_movemask_epi8(m1);
  uint64_t b2 = (uint64_t)(uint32_t)_mm_movemask_epi8(m2);
  uint64_t b3 = (uint64_t)(uint32_t)_mm_movemask_epi8(m3);
  return b0 | (b1 << 16) | (b2 << 32) | (b3 << 48);
}

__attribute__((target("ssse3")))
static int64_t talos_scan_ssse3(const uint8_t *src, int64_t padded_len, uint32_t *dst) {
  static const uint8_t op_tbl_bytes[16] = {
    0x10, 0, ',', ':', 0, '[', ']', '{', '}', 0, 0, 0, 0, 0, 0, 0
  };
  static const uint8_t ws_tbl_bytes[16] = {
    ' ', 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, '\t', '\n', 0xFF, 0xFF, '\r', 0xFF, 0xFF
  };

  const __m128i op_table  = _mm_loadu_si128((const __m128i *)op_tbl_bytes);
  const __m128i ws_table  = _mm_loadu_si128((const __m128i *)ws_tbl_bytes);
  const __m128i v_three   = _mm_set1_epi8(3);
  const __m128i v_0f      = _mm_set1_epi8(0x0F);
  const __m128i v_e0      = _mm_set1_epi8((char)0xE0);
  const __m128i v_quote   = _mm_set1_epi8('"');
  const __m128i v_slash   = _mm_set1_epi8('\\');
  const __m128i v_zero    = _mm_setzero_si128();

  const __m128i t_b1h     = _mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_HIGH);
  const __m128i t_b1l     = _mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_LOW);
  const __m128i t_b2h     = _mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE2_HIGH);
  const __m128i v_max_inc = _mm_loadu_si128((const __m128i *)TALOS_UTF8_MAX_INCOMPLETE_16);

  __m128i utf8_err        = v_zero;
  __m128i prev_input      = v_zero;
  __m128i prev_incomplete = v_zero;

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int64_t  out_idx         = 0;

  for (int64_t off = 0; off < padded_len; off += 64) {
    __m128i c0 = _mm_loadu_si128((const __m128i *)(src + off + 0));
    __m128i c1 = _mm_loadu_si128((const __m128i *)(src + off + 16));
    __m128i c2 = _mm_loadu_si128((const __m128i *)(src + off + 32));
    __m128i c3 = _mm_loadu_si128((const __m128i *)(src + off + 48));

    uint64_t bs_mask = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_slash), _mm_cmpeq_epi8(c1, v_slash),
      _mm_cmpeq_epi8(c2, v_slash), _mm_cmpeq_epi8(c3, v_slash));
    uint64_t qt_raw = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_quote), _mm_cmpeq_epi8(c1, v_quote),
      _mm_cmpeq_epi8(c2, v_quote), _mm_cmpeq_epi8(c3, v_quote));

    /* Exact zero-false-positive PSHUFB op & ws classification */
    __m128i op0 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c0, v_three), 4), v_0f)), c0);
    __m128i op1 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c1, v_three), 4), v_0f)), c1);
    __m128i op2 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c2, v_three), 4), v_0f)), c2);
    __m128i op3 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c3, v_three), 4), v_0f)), c3);
    uint64_t op_mask = x86_movemask4(op0, op1, op2, op3);

    __m128i ws0 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c0), c0);
    __m128i ws1 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c1), c1);
    __m128i ws2 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c2), c2);
    __m128i ws3 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c3), c3);
    uint64_t ws_mask = x86_movemask4(ws0, ws1, ws2, ws3);

    uint64_t ctrl_mask = x86_movemask4(
      _mm_cmpeq_epi8(_mm_and_si128(c0, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c1, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c2, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c3, v_e0), v_zero));

    __m128i or_all = _mm_or_si128(_mm_or_si128(c0, c1), _mm_or_si128(c2, c3));
    if (_mm_movemask_epi8(or_all) == 0) {
      utf8_err        = _mm_or_si128(utf8_err, prev_incomplete);
      prev_input      = c3;
      prev_incomplete = v_zero;
    } else {
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c0, prev_input, t_b1h, t_b1l, t_b2h));
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c1, c0,         t_b1h, t_b1l, t_b2h));
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c2, c1,         t_b1h, t_b1l, t_b2h));
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c3, c2,         t_b1h, t_b1l, t_b2h));
      prev_incomplete = _mm_subs_epu8(c3, v_max_inc);
      prev_input      = c3;
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);

    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  utf8_err = _mm_or_si128(utf8_err, prev_incomplete);
  int utf8_bad = (_mm_movemask_epi8(_mm_cmpeq_epi8(utf8_err, v_zero)) != 0xFFFF);

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_bad)              return -3;
  if (out_idx == 0)          return -4;
  return out_idx;
}

__attribute__((target("avx2,pclmul,popcnt")))
static inline uint64_t talos_prefix_xor_pclmul(uint64_t x) {
  __m128i v = _mm_cvtsi64_si128((long long)x);
  __m128i ones = _mm_set1_epi8((char)0xFF);
  return (uint64_t)_mm_cvtsi128_si64(_mm_clmulepi64_si128(v, ones, 0x00));
}

__attribute__((target("avx2")))
static inline __m256i avx2_prev(__m256i curr, __m256i prev, const int n) {
  __m256i prev_hi_curr_lo = _mm256_permute2x128_si256(prev, curr, 0x21);
  if (n == 1) return _mm256_alignr_epi8(curr, prev_hi_curr_lo, 15);
  if (n == 2) return _mm256_alignr_epi8(curr, prev_hi_curr_lo, 14);
  return _mm256_alignr_epi8(curr, prev_hi_curr_lo, 13);
}

__attribute__((target("avx2")))
static inline __m256i avx2_utf8_check_chunk(
    __m256i input,
    __m256i prev,
    __m256i t_b1h,
    __m256i t_b1l,
    __m256i t_b2h) {
  __m256i prev1 = avx2_prev(input, prev, 1);
  __m256i prev2 = avx2_prev(input, prev, 2);
  __m256i prev3 = avx2_prev(input, prev, 3);

  __m256i v_0f  = _mm256_set1_epi8(0x0F);
  __m256i b1h   = _mm256_shuffle_epi8(t_b1h, _mm256_and_si256(_mm256_srli_epi16(prev1, 4), v_0f));
  __m256i b1l   = _mm256_shuffle_epi8(t_b1l, _mm256_and_si256(prev1, v_0f));
  __m256i b2h   = _mm256_shuffle_epi8(t_b2h, _mm256_and_si256(_mm256_srli_epi16(input, 4), v_0f));
  __m256i sc    = _mm256_and_si256(_mm256_and_si256(b1h, b1l), b2h);

  __m256i is3   = _mm256_subs_epu8(prev2, _mm256_set1_epi8((char)(0xE0 - 0x80)));
  __m256i is4   = _mm256_subs_epu8(prev3, _mm256_set1_epi8((char)(0xF0 - 0x80)));
  __m256i must23_80 = _mm256_and_si256(_mm256_or_si256(is3, is4), _mm256_set1_epi8((char)0x80));
  return _mm256_xor_si256(must23_80, sc);
}

__attribute__((target("avx2,pclmul,popcnt")))
static int64_t talos_scan_avx2(const uint8_t *src, int64_t padded_len, uint32_t *dst) {
  static const uint8_t op_tbl_bytes[16] = {
    0x10, 0, ',', ':', 0, '[', ']', '{', '}', 0, 0, 0, 0, 0, 0, 0
  };
  static const uint8_t ws_tbl_bytes[16] = {
    ' ', 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, '\t', '\n', 0xFF, 0xFF, '\r', 0xFF, 0xFF
  };
  static const uint8_t max_inc_32[32] = {
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xEF, 0xDF, 0xBF
  };

  const __m256i op_table  = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)op_tbl_bytes));
  const __m256i ws_table  = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)ws_tbl_bytes));
  const __m256i v_three   = _mm256_set1_epi8(3);
  const __m256i v_0f      = _mm256_set1_epi8(0x0F);
  const __m256i v_e0      = _mm256_set1_epi8((char)0xE0);
  const __m256i v_quote   = _mm256_set1_epi8('"');
  const __m256i v_slash   = _mm256_set1_epi8('\\');
  const __m256i v_zero    = _mm256_setzero_si256();

  const __m256i t_b1h     = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_HIGH));
  const __m256i t_b1l     = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_LOW));
  const __m256i t_b2h     = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE2_HIGH));
  const __m256i v_max_inc = _mm256_loadu_si256((const __m256i *)max_inc_32);

  __m256i utf8_err        = v_zero;
  __m256i prev_input      = v_zero;
  __m256i prev_incomplete = v_zero;

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int64_t  out_idx         = 0;

  for (int64_t off = 0; off < padded_len; off += 64) {
    __m256i c0 = _mm256_loadu_si256((const __m256i *)(src + off + 0));
    __m256i c1 = _mm256_loadu_si256((const __m256i *)(src + off + 32));

    uint64_t bs_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c0, v_slash)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c1, v_slash)) << 32);
    uint64_t qt_raw =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c0, v_quote)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c1, v_quote)) << 32);

    __m256i op0 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(op_table, _mm256_and_si256(_mm256_srli_epi16(_mm256_add_epi8(c0, v_three), 4), v_0f)), c0);
    __m256i op1 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(op_table, _mm256_and_si256(_mm256_srli_epi16(_mm256_add_epi8(c1, v_three), 4), v_0f)), c1);
    uint64_t op_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(op0) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(op1) << 32);

    __m256i ws0 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(ws_table, c0), c0);
    __m256i ws1 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(ws_table, c1), c1);
    uint64_t ws_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(ws0) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(ws1) << 32);

    uint64_t ctrl_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(_mm256_and_si256(c0, v_e0), v_zero)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(_mm256_and_si256(c1, v_e0), v_zero)) << 32);

    __m256i or_all = _mm256_or_si256(c0, c1);
    if (_mm256_movemask_epi8(or_all) == 0) {
      utf8_err        = _mm256_or_si256(utf8_err, prev_incomplete);
      prev_input      = c1;
      prev_incomplete = v_zero;
    } else {
      utf8_err = _mm256_or_si256(utf8_err, avx2_utf8_check_chunk(c0, prev_input, t_b1h, t_b1l, t_b2h));
      utf8_err = _mm256_or_si256(utf8_err, avx2_utf8_check_chunk(c1, c0,         t_b1h, t_b1l, t_b2h));
      prev_incomplete = _mm256_subs_epu8(c1, v_max_inc);
      prev_input      = c1;
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_pclmul);

    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  utf8_err = _mm256_or_si256(utf8_err, prev_incomplete);
  int utf8_bad = (_mm256_testz_si256(utf8_err, utf8_err) == 0);

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_bad)              return -3;
  if (out_idx == 0)          return -4;
  return out_idx;
}

/* Baseline SSE2 UTF-8 scalar DFA fallback for ancient pre-SSSE3 x86_64 CPUs */
static int talos_utf8_dfa_step(int st, uint8_t b) {
  switch (st) {
    case 0:
      if (b <= 0x7F) return 0;
      if (b >= 0xC2 && b <= 0xDF) return 1;
      if (b == 0xE0) return 4;
      if (b >= 0xE1 && b <= 0xEC) return 2;
      if (b == 0xED) return 5;
      if (b >= 0xEE && b <= 0xEF) return 2;
      if (b == 0xF0) return 6;
      if (b >= 0xF1 && b <= 0xF3) return 3;
      if (b == 0xF4) return 7;
      return 12;
    case 1: return (b >= 0x80 && b <= 0xBF) ? 0 : 12;
    case 2: return (b >= 0x80 && b <= 0xBF) ? 1 : 12;
    case 3: return (b >= 0x80 && b <= 0xBF) ? 2 : 12;
    case 4: return (b >= 0xA0 && b <= 0xBF) ? 1 : 12;
    case 5: return (b >= 0x80 && b <= 0x9F) ? 1 : 12;
    case 6: return (b >= 0x90 && b <= 0xBF) ? 2 : 12;
    case 7: return (b >= 0x80 && b <= 0x8F) ? 2 : 12;
    default: return 12;
  }
}

static int64_t talos_scan_sse2(const uint8_t *src, int64_t padded_len, uint32_t *dst) {
  const __m128i v_quote = _mm_set1_epi8('"');
  const __m128i v_slash = _mm_set1_epi8('\\');
  const __m128i v_20    = _mm_set1_epi8(0x20);
  const __m128i v_7b    = _mm_set1_epi8('{');
  const __m128i v_7d    = _mm_set1_epi8('}');
  const __m128i v_comma = _mm_set1_epi8(',');
  const __m128i v_colon = _mm_set1_epi8(':');
  const __m128i v_tab   = _mm_set1_epi8('\t');
  const __m128i v_nl    = _mm_set1_epi8('\n');
  const __m128i v_cr    = _mm_set1_epi8('\r');
  const __m128i v_e0    = _mm_set1_epi8((char)0xE0);
  const __m128i v_zero  = _mm_setzero_si128();

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int      utf8_st         = 0;
  int64_t  out_idx         = 0;

  for (int64_t off = 0; off < padded_len; off += 64) {
    __m128i c0 = _mm_loadu_si128((const __m128i *)(src + off + 0));
    __m128i c1 = _mm_loadu_si128((const __m128i *)(src + off + 16));
    __m128i c2 = _mm_loadu_si128((const __m128i *)(src + off + 32));
    __m128i c3 = _mm_loadu_si128((const __m128i *)(src + off + 48));

    uint64_t bs_mask = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_slash), _mm_cmpeq_epi8(c1, v_slash),
      _mm_cmpeq_epi8(c2, v_slash), _mm_cmpeq_epi8(c3, v_slash));
    uint64_t qt_raw = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_quote), _mm_cmpeq_epi8(c1, v_quote),
      _mm_cmpeq_epi8(c2, v_quote), _mm_cmpeq_epi8(c3, v_quote));

#define SSE2_OP(v) _mm_or_si128( \
      _mm_or_si128(_mm_cmpeq_epi8(_mm_or_si128((v), v_20), v_7b), \
                   _mm_cmpeq_epi8(_mm_or_si128((v), v_20), v_7d)), \
      _mm_or_si128(_mm_cmpeq_epi8((v), v_comma), _mm_cmpeq_epi8((v), v_colon)))
#define SSE2_WS(v) _mm_or_si128( \
      _mm_or_si128(_mm_cmpeq_epi8((v), v_20), _mm_cmpeq_epi8((v), v_tab)), \
      _mm_or_si128(_mm_cmpeq_epi8((v), v_nl), _mm_cmpeq_epi8((v), v_cr)))

    uint64_t op_mask = x86_movemask4(SSE2_OP(c0), SSE2_OP(c1), SSE2_OP(c2), SSE2_OP(c3));
    uint64_t ws_mask = x86_movemask4(SSE2_WS(c0), SSE2_WS(c1), SSE2_WS(c2), SSE2_WS(c3));
    uint64_t ctrl_mask = x86_movemask4(
      _mm_cmpeq_epi8(_mm_and_si128(c0, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c1, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c2, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c3, v_e0), v_zero));

#undef SSE2_OP
#undef SSE2_WS

    __m128i or_all = _mm_or_si128(_mm_or_si128(c0, c1), _mm_or_si128(c2, c3));
    if (_mm_movemask_epi8(or_all) == 0) {
      utf8_st = (utf8_st == 0) ? 0 : 12;
    } else {
      for (int k = 0; k < 64 && utf8_st != 12; ++k) {
        utf8_st = talos_utf8_dfa_step(utf8_st, src[off + k]);
      }
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);

    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_st != 0)          return -3;
  if (out_idx == 0)          return -4;
  return out_idx;
}

int64_t talos_scan_simd(const uint8_t *src, int64_t padded_len, uint32_t *dst) {
  if (padded_len < 0 || padded_len > 0xFFFF0000LL) return -5;
  if (__builtin_cpu_supports("avx2") &&
      __builtin_cpu_supports("pclmul") &&
      __builtin_cpu_supports("popcnt")) {
    return talos_scan_avx2(src, padded_len, dst);
  }
  if (__builtin_cpu_supports("ssse3")) {
    return talos_scan_ssse3(src, padded_len, dst);
  }
  return talos_scan_sse2(src, padded_len, dst);
}

__attribute__((target("ssse3")))
static int64_t talos_scan_ndjson_ssse3(
    const uint8_t *src, int64_t padded_len, uint32_t *dst,
    uint32_t *doc_starts, int64_t doc_cap, int64_t *doc_count_out) {
  static const uint8_t op_tbl_bytes[16] = {
    0x10, 0, ',', ':', 0, '[', ']', '{', '}', 0, 0, 0, 0, 0, 0, 0
  };
  static const uint8_t ws_tbl_bytes[16] = {
    ' ', 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, '\t', '\n', 0xFF, 0xFF, '\r', 0xFF, 0xFF
  };

  const __m128i op_table  = _mm_loadu_si128((const __m128i *)op_tbl_bytes);
  const __m128i ws_table  = _mm_loadu_si128((const __m128i *)ws_tbl_bytes);
  const __m128i v_three   = _mm_set1_epi8(3);
  const __m128i v_0f      = _mm_set1_epi8(0x0F);
  const __m128i v_e0      = _mm_set1_epi8((char)0xE0);
  const __m128i v_nl      = _mm_set1_epi8('\n');
  const __m128i v_quote   = _mm_set1_epi8('"');
  const __m128i v_slash   = _mm_set1_epi8('\\');
  const __m128i v_zero    = _mm_setzero_si128();

  const __m128i t_b1h     = _mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_HIGH);
  const __m128i t_b1l     = _mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_LOW);
  const __m128i t_b2h     = _mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE2_HIGH);
  const __m128i v_max_inc = _mm_loadu_si128((const __m128i *)TALOS_UTF8_MAX_INCOMPLETE_16);

  __m128i utf8_err        = v_zero;
  __m128i prev_input      = v_zero;
  __m128i prev_incomplete = v_zero;

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int64_t  out_idx         = 0;
  int64_t  doc_idx         = 0;
  int      waiting         = 1;

  for (int64_t off = 0; off < padded_len; off += 64) {
    __m128i c0 = _mm_loadu_si128((const __m128i *)(src + off + 0));
    __m128i c1 = _mm_loadu_si128((const __m128i *)(src + off + 16));
    __m128i c2 = _mm_loadu_si128((const __m128i *)(src + off + 32));
    __m128i c3 = _mm_loadu_si128((const __m128i *)(src + off + 48));

    uint64_t bs_mask = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_slash), _mm_cmpeq_epi8(c1, v_slash),
      _mm_cmpeq_epi8(c2, v_slash), _mm_cmpeq_epi8(c3, v_slash));
    uint64_t qt_raw = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_quote), _mm_cmpeq_epi8(c1, v_quote),
      _mm_cmpeq_epi8(c2, v_quote), _mm_cmpeq_epi8(c3, v_quote));

    __m128i op0 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c0, v_three), 4), v_0f)), c0);
    __m128i op1 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c1, v_three), 4), v_0f)), c1);
    __m128i op2 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c2, v_three), 4), v_0f)), c2);
    __m128i op3 = _mm_cmpeq_epi8(_mm_shuffle_epi8(op_table, _mm_and_si128(_mm_srli_epi16(_mm_add_epi8(c3, v_three), 4), v_0f)), c3);
    uint64_t op_mask = x86_movemask4(op0, op1, op2, op3);

    __m128i ws0 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c0), c0);
    __m128i ws1 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c1), c1);
    __m128i ws2 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c2), c2);
    __m128i ws3 = _mm_cmpeq_epi8(_mm_shuffle_epi8(ws_table, c3), c3);
    uint64_t ws_mask = x86_movemask4(ws0, ws1, ws2, ws3);

    uint64_t ctrl_mask = x86_movemask4(
      _mm_cmpeq_epi8(_mm_and_si128(c0, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c1, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c2, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c3, v_e0), v_zero));
    uint64_t nl_mask = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_nl), _mm_cmpeq_epi8(c1, v_nl),
      _mm_cmpeq_epi8(c2, v_nl), _mm_cmpeq_epi8(c3, v_nl));

    __m128i or_all = _mm_or_si128(_mm_or_si128(c0, c1), _mm_or_si128(c2, c3));
    if (_mm_movemask_epi8(or_all) == 0) {
      utf8_err        = _mm_or_si128(utf8_err, prev_incomplete);
      prev_input      = c3;
      prev_incomplete = v_zero;
    } else {
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c0, prev_input, t_b1h, t_b1l, t_b2h));
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c1, c0,         t_b1h, t_b1l, t_b2h));
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c2, c1,         t_b1h, t_b1l, t_b2h));
      utf8_err = _mm_or_si128(utf8_err, sse_utf8_check_chunk_ssse3(c3, c2,         t_b1h, t_b1l, t_b2h));
      prev_incomplete = _mm_subs_epu8(c3, v_max_inc);
      prev_input      = c3;
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);

    if (waiting || nl_mask != 0ULL) {
      if (__builtin_expect(doc_idx + 34 >= doc_cap, 0)) return -6;
      doc_idx = talos_record_ndjson_starts(doc_starts, doc_idx, out_idx, structurals, nl_mask, &waiting);
    }
    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  utf8_err = _mm_or_si128(utf8_err, prev_incomplete);
  int utf8_bad = (_mm_movemask_epi8(_mm_cmpeq_epi8(utf8_err, v_zero)) != 0xFFFF);

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_bad)              return -3;
  if (out_idx == 0)          return -4;
  doc_starts[doc_idx] = (uint32_t)out_idx;
  *doc_count_out = doc_idx;
  return out_idx;
}

__attribute__((target("avx2,pclmul,popcnt")))
static int64_t talos_scan_ndjson_avx2(
    const uint8_t *src, int64_t padded_len, uint32_t *dst,
    uint32_t *doc_starts, int64_t doc_cap, int64_t *doc_count_out) {
  static const uint8_t op_tbl_bytes[16] = {
    0x10, 0, ',', ':', 0, '[', ']', '{', '}', 0, 0, 0, 0, 0, 0, 0
  };
  static const uint8_t ws_tbl_bytes[16] = {
    ' ', 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, '\t', '\n', 0xFF, 0xFF, '\r', 0xFF, 0xFF
  };
  static const uint8_t max_inc_32[32] = {
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF,
    0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xEF, 0xDF, 0xBF
  };

  const __m256i op_table  = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)op_tbl_bytes));
  const __m256i ws_table  = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)ws_tbl_bytes));
  const __m256i v_three   = _mm256_set1_epi8(3);
  const __m256i v_0f      = _mm256_set1_epi8(0x0F);
  const __m256i v_e0      = _mm256_set1_epi8((char)0xE0);
  const __m256i v_nl      = _mm256_set1_epi8('\n');
  const __m256i v_quote   = _mm256_set1_epi8('"');
  const __m256i v_slash   = _mm256_set1_epi8('\\');
  const __m256i v_zero    = _mm256_setzero_si256();

  const __m256i t_b1h     = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_HIGH));
  const __m256i t_b1l     = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE1_LOW));
  const __m256i t_b2h     = _mm256_broadcastsi128_si256(_mm_loadu_si128((const __m128i *)TALOS_UTF8_BYTE2_HIGH));
  const __m256i v_max_inc = _mm256_loadu_si256((const __m256i *)max_inc_32);

  __m256i utf8_err        = v_zero;
  __m256i prev_input      = v_zero;
  __m256i prev_incomplete = v_zero;

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int64_t  out_idx         = 0;
  int64_t  doc_idx         = 0;
  int      waiting         = 1;

  for (int64_t off = 0; off < padded_len; off += 64) {
    __m256i c0 = _mm256_loadu_si256((const __m256i *)(src + off + 0));
    __m256i c1 = _mm256_loadu_si256((const __m256i *)(src + off + 32));

    uint64_t bs_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c0, v_slash)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c1, v_slash)) << 32);
    uint64_t qt_raw =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c0, v_quote)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c1, v_quote)) << 32);

    __m256i op0 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(op_table, _mm256_and_si256(_mm256_srli_epi16(_mm256_add_epi8(c0, v_three), 4), v_0f)), c0);
    __m256i op1 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(op_table, _mm256_and_si256(_mm256_srli_epi16(_mm256_add_epi8(c1, v_three), 4), v_0f)), c1);
    uint64_t op_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(op0) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(op1) << 32);

    __m256i ws0 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(ws_table, c0), c0);
    __m256i ws1 = _mm256_cmpeq_epi8(_mm256_shuffle_epi8(ws_table, c1), c1);
    uint64_t ws_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(ws0) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(ws1) << 32);

    uint64_t ctrl_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(_mm256_and_si256(c0, v_e0), v_zero)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(_mm256_and_si256(c1, v_e0), v_zero)) << 32);
    uint64_t nl_mask =
      (uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c0, v_nl)) |
      ((uint64_t)(uint32_t)_mm256_movemask_epi8(_mm256_cmpeq_epi8(c1, v_nl)) << 32);

    __m256i or_all = _mm256_or_si256(c0, c1);
    if (_mm256_movemask_epi8(or_all) == 0) {
      utf8_err        = _mm256_or_si256(utf8_err, prev_incomplete);
      prev_input      = c1;
      prev_incomplete = v_zero;
    } else {
      utf8_err = _mm256_or_si256(utf8_err, avx2_utf8_check_chunk(c0, prev_input, t_b1h, t_b1l, t_b2h));
      utf8_err = _mm256_or_si256(utf8_err, avx2_utf8_check_chunk(c1, c0,         t_b1h, t_b1l, t_b2h));
      prev_incomplete = _mm256_subs_epu8(c1, v_max_inc);
      prev_input      = c1;
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_pclmul);

    if (waiting || nl_mask != 0ULL) {
      if (__builtin_expect(doc_idx + 34 >= doc_cap, 0)) return -6;
      doc_idx = talos_record_ndjson_starts(doc_starts, doc_idx, out_idx, structurals, nl_mask, &waiting);
    }
    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  utf8_err = _mm256_or_si256(utf8_err, prev_incomplete);
  int utf8_bad = (_mm256_testz_si256(utf8_err, utf8_err) == 0);

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_bad)              return -3;
  if (out_idx == 0)          return -4;
  doc_starts[doc_idx] = (uint32_t)out_idx;
  *doc_count_out = doc_idx;
  return out_idx;
}

static int64_t talos_scan_ndjson_sse2(
    const uint8_t *src, int64_t padded_len, uint32_t *dst,
    uint32_t *doc_starts, int64_t doc_cap, int64_t *doc_count_out) {
  const __m128i v_quote = _mm_set1_epi8('"');
  const __m128i v_slash = _mm_set1_epi8('\\');
  const __m128i v_20    = _mm_set1_epi8(0x20);
  const __m128i v_7b    = _mm_set1_epi8('{');
  const __m128i v_7d    = _mm_set1_epi8('}');
  const __m128i v_comma = _mm_set1_epi8(',');
  const __m128i v_colon = _mm_set1_epi8(':');
  const __m128i v_tab   = _mm_set1_epi8('\t');
  const __m128i v_nl    = _mm_set1_epi8('\n');
  const __m128i v_cr    = _mm_set1_epi8('\r');
  const __m128i v_e0    = _mm_set1_epi8((char)0xE0);
  const __m128i v_zero  = _mm_setzero_si128();

  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int      utf8_st         = 0;
  int64_t  out_idx         = 0;
  int64_t  doc_idx         = 0;
  int      waiting         = 1;

  for (int64_t off = 0; off < padded_len; off += 64) {
    __m128i c0 = _mm_loadu_si128((const __m128i *)(src + off + 0));
    __m128i c1 = _mm_loadu_si128((const __m128i *)(src + off + 16));
    __m128i c2 = _mm_loadu_si128((const __m128i *)(src + off + 32));
    __m128i c3 = _mm_loadu_si128((const __m128i *)(src + off + 48));

    uint64_t bs_mask = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_slash), _mm_cmpeq_epi8(c1, v_slash),
      _mm_cmpeq_epi8(c2, v_slash), _mm_cmpeq_epi8(c3, v_slash));
    uint64_t qt_raw = x86_movemask4(
      _mm_cmpeq_epi8(c0, v_quote), _mm_cmpeq_epi8(c1, v_quote),
      _mm_cmpeq_epi8(c2, v_quote), _mm_cmpeq_epi8(c3, v_quote));

#define SSE2_OP(v) _mm_or_si128( \
      _mm_or_si128(_mm_cmpeq_epi8(_mm_or_si128((v), v_20), v_7b), \
                   _mm_cmpeq_epi8(_mm_or_si128((v), v_20), v_7d)), \
      _mm_or_si128(_mm_cmpeq_epi8((v), v_comma), _mm_cmpeq_epi8((v), v_colon)))

    __m128i nl0 = _mm_cmpeq_epi8(c0, v_nl);
    __m128i nl1 = _mm_cmpeq_epi8(c1, v_nl);
    __m128i nl2 = _mm_cmpeq_epi8(c2, v_nl);
    __m128i nl3 = _mm_cmpeq_epi8(c3, v_nl);

#define SSE2_WS_NL(v, nl) _mm_or_si128( \
      _mm_or_si128(_mm_cmpeq_epi8((v), v_20), _mm_cmpeq_epi8((v), v_tab)), \
      _mm_or_si128((nl), _mm_cmpeq_epi8((v), v_cr)))

    uint64_t op_mask = x86_movemask4(SSE2_OP(c0), SSE2_OP(c1), SSE2_OP(c2), SSE2_OP(c3));
    uint64_t ws_mask = x86_movemask4(SSE2_WS_NL(c0, nl0), SSE2_WS_NL(c1, nl1),
                                     SSE2_WS_NL(c2, nl2), SSE2_WS_NL(c3, nl3));
    uint64_t nl_mask = x86_movemask4(nl0, nl1, nl2, nl3);
    uint64_t ctrl_mask = x86_movemask4(
      _mm_cmpeq_epi8(_mm_and_si128(c0, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c1, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c2, v_e0), v_zero),
      _mm_cmpeq_epi8(_mm_and_si128(c3, v_e0), v_zero));

#undef SSE2_OP
#undef SSE2_WS_NL

    __m128i or_all = _mm_or_si128(_mm_or_si128(c0, c1), _mm_or_si128(c2, c3));
    if (_mm_movemask_epi8(or_all) == 0) {
      utf8_st = (utf8_st == 0) ? 0 : 12;
    } else {
      for (int k = 0; k < 64 && utf8_st != 12; ++k) {
        utf8_st = talos_utf8_dfa_step(utf8_st, src[off + k]);
      }
    }

    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);

    if (waiting || nl_mask != 0ULL) {
      if (__builtin_expect(doc_idx + 34 >= doc_cap, 0)) return -6;
      doc_idx = talos_record_ndjson_starts(doc_starts, doc_idx, out_idx, structurals, nl_mask, &waiting);
    }
    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_st != 0)          return -3;
  if (out_idx == 0)          return -4;
  doc_starts[doc_idx] = (uint32_t)out_idx;
  *doc_count_out = doc_idx;
  return out_idx;
}

int64_t talos_scan_ndjson_simd(
    const uint8_t *src,
    int64_t padded_len,
    uint32_t *dst,
    uint32_t *doc_starts,
    int64_t doc_cap,
    int64_t *doc_count_out) {
  if (padded_len < 0 || padded_len > 0xFFFF0000LL) return -5;
  if (__builtin_cpu_supports("avx2") &&
      __builtin_cpu_supports("pclmul") &&
      __builtin_cpu_supports("popcnt")) {
    return talos_scan_ndjson_avx2(src, padded_len, dst, doc_starts, doc_cap, doc_count_out);
  }
  if (__builtin_cpu_supports("ssse3")) {
    return talos_scan_ndjson_ssse3(src, padded_len, dst, doc_starts, doc_cap, doc_count_out);
  }
  return talos_scan_ndjson_sse2(src, padded_len, dst, doc_starts, doc_cap, doc_count_out);
}

/* ============================================================================
 * Portable C fallback (for non-ARM64 / non-x86_64 targets)
 * ============================================================================ */

#else

static int talos_utf8_dfa_step(int st, uint8_t b) {
  switch (st) {
    case 0:
      if (b <= 0x7F) return 0;
      if (b >= 0xC2 && b <= 0xDF) return 1;
      if (b == 0xE0) return 4;
      if (b >= 0xE1 && b <= 0xEC) return 2;
      if (b == 0xED) return 5;
      if (b >= 0xEE && b <= 0xEF) return 2;
      if (b == 0xF0) return 6;
      if (b >= 0xF1 && b <= 0xF3) return 3;
      if (b == 0xF4) return 7;
      return 12;
    case 1: return (b >= 0x80 && b <= 0xBF) ? 0 : 12;
    case 2: return (b >= 0x80 && b <= 0xBF) ? 1 : 12;
    case 3: return (b >= 0x80 && b <= 0xBF) ? 2 : 12;
    case 4: return (b >= 0xA0 && b <= 0xBF) ? 1 : 12;
    case 5: return (b >= 0x80 && b <= 0x9F) ? 1 : 12;
    case 6: return (b >= 0x90 && b <= 0xBF) ? 2 : 12;
    case 7: return (b >= 0x80 && b <= 0x8F) ? 2 : 12;
    default: return 12;
  }
}

int64_t talos_scan_simd(const uint8_t *src, int64_t padded_len, uint32_t *dst) {
  if (padded_len < 0 || padded_len > 0xFFFF0000LL) return -5;
  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int      utf8_st         = 0;
  int64_t  out_idx         = 0;

  for (int64_t off = 0; off < padded_len; off += 64) {
    uint64_t bs_mask = 0, qt_raw = 0, op_mask = 0, ws_mask = 0, ctrl_mask = 0;
    for (int k = 0; k < 64; ++k) {
      uint8_t b = src[off + k];
      uint64_t bit = 1ULL << k;
      if (b == '\\') bs_mask |= bit;
      if (b == '"')  qt_raw  |= bit;
      if (b == ',' || b == ':' || b == '[' || b == ']' || b == '{' || b == '}') op_mask |= bit;
      if (b == ' ' || b == '\t' || b == '\n' || b == '\r') ws_mask |= bit;
      if (b < 0x20) ctrl_mask |= bit;
      if (utf8_st != 12) utf8_st = talos_utf8_dfa_step(utf8_st, b);
    }
    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);
    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_st != 0)          return -3;
  if (out_idx == 0)          return -4;
  return out_idx;
}

int64_t talos_scan_ndjson_simd(
    const uint8_t *src,
    int64_t padded_len,
    uint32_t *dst,
    uint32_t *doc_starts,
    int64_t doc_cap,
    int64_t *doc_count_out) {
  if (padded_len < 0 || padded_len > 0xFFFF0000LL) return -5;
  uint64_t next_is_esc     = 0ULL;
  uint64_t prev_outside    = ~0ULL;
  uint64_t prev_scalar_end = 1ULL;
  uint64_t unesc_err       = 0ULL;
  int      utf8_st         = 0;
  int64_t  out_idx         = 0;
  int64_t  doc_idx         = 0;
  int      waiting         = 1;

  for (int64_t off = 0; off < padded_len; off += 64) {
    uint64_t bs_mask = 0, qt_raw = 0, op_mask = 0, ws_mask = 0, ctrl_mask = 0, nl_mask = 0;
    for (int k = 0; k < 64; ++k) {
      uint8_t b = src[off + k];
      uint64_t bit = 1ULL << k;
      if (b == '\\') bs_mask |= bit;
      if (b == '"')  qt_raw  |= bit;
      if (b == ',' || b == ':' || b == '[' || b == ']' || b == '{' || b == '}') op_mask |= bit;
      if (b == ' ' || b == '\t' || b == '\n' || b == '\r') ws_mask |= bit;
      if (b == '\n') nl_mask |= bit;
      if (b < 0x20) ctrl_mask |= bit;
      if (utf8_st != 12) utf8_st = talos_utf8_dfa_step(utf8_st, b);
    }
    uint64_t structurals = talos_structural_step(
      bs_mask, qt_raw, op_mask, ws_mask, ctrl_mask,
      &next_is_esc, &prev_outside, &prev_scalar_end, &unesc_err,
      talos_prefix_xor_scalar);
    if (waiting || nl_mask != 0ULL) {
      if (__builtin_expect(doc_idx + 34 >= doc_cap, 0)) return -6;
      doc_idx = talos_record_ndjson_starts(doc_starts, doc_idx, out_idx, structurals, nl_mask, &waiting);
    }
    out_idx = talos_write_bit_indexes(dst, out_idx, (uint32_t)off, structurals);
  }

  if (~prev_outside != 0ULL) return -1;
  if (unesc_err != 0ULL)     return -2;
  if (utf8_st != 0)          return -3;
  if (out_idx == 0)          return -4;
  doc_starts[doc_idx] = (uint32_t)out_idx;
  *doc_count_out = doc_idx;
  return out_idx;
}

#endif
