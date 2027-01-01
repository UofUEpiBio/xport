/* clang-format Language: C */

#ifndef XPORT_UTF8_H
#define XPORT_UTF8_H

#include <stddef.h>
#include <stdint.h>
#include <string.h>

/* Include before the consumer's headers, whose unprefixed macros collide with names in the intrinsic headers. */
#if defined(__GNUC__) && defined(__aarch64__)
#define XP_UTF8_SIMD 1
#define XP_UTF8_TARGET
#include <arm_neon.h>
#elif defined(__GNUC__) && (defined(__x86_64__) || defined(__i386__))
#define XP_UTF8_SIMD 1
#define XP_UTF8_TARGET __attribute__((target("ssse3")))
#include <tmmintrin.h>
#endif

static inline int xp_utf8_valid_scalar(const char *s, size_t len) {
	const unsigned char *p = (const unsigned char *)s;
	size_t i = 0;
	while (i < len) {
		unsigned char c = p[i];
		size_t extra;
		uint32_t min, cp;
		if (c < 0x80) {
			uint64_t block;
			i++;
			while (len - i >= sizeof block) {
				memcpy(&block, p + i, sizeof block);
				if (block & 0x8080808080808080ull) {
					break;
				}

				i += sizeof block;
			}

			continue;
		} else if ((c & 0xE0) == 0xC0) {
			extra = 1, min = 0x80, cp = c & 0x1F;
		} else if ((c & 0xF0) == 0xE0) {
			extra = 2, min = 0x800, cp = c & 0x0F;
		} else if ((c & 0xF8) == 0xF0) {
			extra = 3, min = 0x10000, cp = c & 0x07;
		} else {
			return 0;
		}

		if (i + extra >= len) {
			return 0;
		}

		for (size_t k = 1; k <= extra; k++) {
			if ((p[i + k] & 0xC0) != 0x80) {
				return 0;
			}

			cp = (cp << 6) | (p[i + k] & 0x3F);
		}

		if (cp < min || cp > 0x10FFFF || (cp >= 0xD800 && cp <= 0xDFFF)) {
			return 0;
		}

		i += extra + 1;
	}

	return 1;
}

#ifdef XP_UTF8_SIMD
/* Keiser and Lemire, "Validating UTF-8 in less than one instruction per byte". */
#if defined(__aarch64__)
typedef uint8x16_t xp_v16;
static inline xp_v16 xp_v16_load(const void *p) { return vld1q_u8((const uint8_t *)p); }
static inline xp_v16 xp_v16_splat(uint8_t x) { return vdupq_n_u8(x); }
static inline xp_v16 xp_v16_and(xp_v16 a, xp_v16 b) { return vandq_u8(a, b); }
static inline xp_v16 xp_v16_or(xp_v16 a, xp_v16 b) { return vorrq_u8(a, b); }
static inline xp_v16 xp_v16_xor(xp_v16 a, xp_v16 b) { return veorq_u8(a, b); }
static inline xp_v16 xp_v16_minus(xp_v16 a, xp_v16 b) { return vqsubq_u8(a, b); }
static inline xp_v16 xp_v16_high(xp_v16 a) { return vshrq_n_u8(a, 4); }
static inline xp_v16 xp_v16_lookup(xp_v16 table, xp_v16 i) { return vqtbl1q_u8(table, i); }
static inline int xp_v16_is_ascii(xp_v16 a) { return vmaxvq_u8(a) < 0x80; }
static inline int xp_v16_is_zero(xp_v16 a) { return vmaxvq_u8(a) == 0; }
/* The last n bytes of the previous block followed by the first 16 - n of this one. */
#define XP_V16_BACK(cur, last, n) vextq_u8(last, cur, 16 - (n))
#else
typedef __m128i xp_v16;
XP_UTF8_TARGET static inline xp_v16 xp_v16_load(const void *p) { return _mm_loadu_si128((const __m128i *)p); }
XP_UTF8_TARGET static inline xp_v16 xp_v16_splat(uint8_t x) { return _mm_set1_epi8((char)x); }
XP_UTF8_TARGET static inline xp_v16 xp_v16_and(xp_v16 a, xp_v16 b) { return _mm_and_si128(a, b); }
XP_UTF8_TARGET static inline xp_v16 xp_v16_or(xp_v16 a, xp_v16 b) { return _mm_or_si128(a, b); }
XP_UTF8_TARGET static inline xp_v16 xp_v16_xor(xp_v16 a, xp_v16 b) { return _mm_xor_si128(a, b); }
XP_UTF8_TARGET static inline xp_v16 xp_v16_minus(xp_v16 a, xp_v16 b) { return _mm_subs_epu8(a, b); }

XP_UTF8_TARGET static inline xp_v16 xp_v16_high(xp_v16 a) {
	return _mm_and_si128(_mm_srli_epi16(a, 4), _mm_set1_epi8(15));
}

XP_UTF8_TARGET static inline xp_v16 xp_v16_lookup(xp_v16 table, xp_v16 i) { return _mm_shuffle_epi8(table, i); }
XP_UTF8_TARGET static inline int xp_v16_is_ascii(xp_v16 a) { return !_mm_movemask_epi8(a); }

XP_UTF8_TARGET static inline int xp_v16_is_zero(xp_v16 a) {
	return _mm_movemask_epi8(_mm_cmpeq_epi8(a, _mm_setzero_si128())) == 0xFFFF;
}

#define XP_V16_BACK(cur, last, n) _mm_alignr_epi8(cur, last, 16 - (n))
#endif

/* The ways a pair of adjacent bytes can be wrong, one bit each. */
enum {
	XP_UTF8_SHORT = 1,
	XP_UTF8_LONG = 2,
	XP_UTF8_OVERLONG3 = 4,
	XP_UTF8_LARGE = 8,
	XP_UTF8_SURROGATE = 16,
	XP_UTF8_OVERLONG2 = 32,
	XP_UTF8_LARGE1000 = 64,
	XP_UTF8_OVERLONG4 = 64,
	XP_UTF8_CONTS = 128,
	XP_UTF8_CARRY = XP_UTF8_SHORT | XP_UTF8_LONG | XP_UTF8_CONTS
};

/* The faults each nibble allows: high and low of the first byte, then high of the second. */
XP_UTF8_TARGET static inline xp_v16 xp_utf8_pairs(xp_v16 first, xp_v16 second) {
	enum {
		S = XP_UTF8_SHORT,
		L = XP_UTF8_LONG,
		C = XP_UTF8_CARRY,
		T = XP_UTF8_CONTS,
		BIG = XP_UTF8_CARRY | XP_UTF8_LARGE | XP_UTF8_LARGE1000,
		CONT = XP_UTF8_LONG | XP_UTF8_OVERLONG2 | XP_UTF8_CONTS
	};
	static const uint8_t first_high[16] = {L,
					       L,
					       L,
					       L,
					       L,
					       L,
					       L,
					       L,
					       T,
					       T,
					       T,
					       T,
					       S | XP_UTF8_OVERLONG2,
					       S,
					       S | XP_UTF8_OVERLONG3 | XP_UTF8_SURROGATE,
					       S | XP_UTF8_LARGE | XP_UTF8_LARGE1000 | XP_UTF8_OVERLONG4};
	static const uint8_t first_low[16] = {C | XP_UTF8_OVERLONG3 | XP_UTF8_OVERLONG2 | XP_UTF8_OVERLONG4,
					      C | XP_UTF8_OVERLONG2,
					      C,
					      C,
					      C | XP_UTF8_LARGE,
					      BIG,
					      BIG,
					      BIG,
					      BIG,
					      BIG,
					      BIG,
					      BIG,
					      BIG,
					      BIG | XP_UTF8_SURROGATE,
					      BIG,
					      BIG};
	static const uint8_t second_high[16] = {S,
						S,
						S,
						S,
						S,
						S,
						S,
						S,
						CONT | XP_UTF8_OVERLONG3 | XP_UTF8_LARGE1000 | XP_UTF8_OVERLONG4,
						CONT | XP_UTF8_OVERLONG3 | XP_UTF8_LARGE,
						CONT | XP_UTF8_SURROGATE | XP_UTF8_LARGE,
						CONT | XP_UTF8_SURROGATE | XP_UTF8_LARGE,
						S,
						S,
						S,
						S};
	const xp_v16 high = xp_v16_lookup(xp_v16_load(first_high), xp_v16_high(first));
	const xp_v16 low = xp_v16_lookup(xp_v16_load(first_low), xp_v16_and(first, xp_v16_splat(15)));
	const xp_v16 next = xp_v16_lookup(xp_v16_load(second_high), xp_v16_high(second));
	return xp_v16_and(xp_v16_and(high, low), next);
}

/* Non-zero bytes mark faults. A third or fourth byte must be a second continuation in a row, and no other may. */
XP_UTF8_TARGET static inline xp_v16 xp_utf8_check_block(xp_v16 cur, xp_v16 last) {
	const xp_v16 pairs = xp_utf8_pairs(XP_V16_BACK(cur, last, 1), cur);
	const xp_v16 third = xp_v16_minus(XP_V16_BACK(cur, last, 2), xp_v16_splat(0xE0 - 0x80));
	const xp_v16 fourth = xp_v16_minus(XP_V16_BACK(cur, last, 3), xp_v16_splat(0xF0 - 0x80));
	return xp_v16_xor(xp_v16_and(xp_v16_or(third, fourth), xp_v16_splat(0x80)), pairs);
}

XP_UTF8_TARGET static inline int xp_utf8_valid_simd(const char *s, size_t len) {
	/* An ASCII block is only checked for a sequence the block before it left unfinished. */
	static const uint8_t longest_tail[16] = {255, 255, 255, 255, 255, 255,	255,  255,
						 255, 255, 255, 255, 255, 0xEF, 0xDF, 0xBF};
	xp_v16 faults = xp_v16_splat(0);
	xp_v16 last = xp_v16_splat(0);
	size_t i = 0;
	for (; len - i >= 16; i += 16) {
		const xp_v16 cur = xp_v16_load(s + i);
		faults = xp_v16_or(faults, xp_v16_is_ascii(cur) ? xp_v16_minus(last, xp_v16_load(longest_tail))
								: xp_utf8_check_block(cur, last));
		last = cur;
	}

	/* The padding is ASCII, so it also catches a sequence cut off at the end. */
	uint8_t rest[16] = {0};
	memcpy(rest, s + i, len - i);
	return xp_v16_is_zero(xp_v16_or(faults, xp_utf8_check_block(xp_v16_load(rest), last)));
}
#endif

static inline int xp_utf8_valid(const char *s, size_t len) {
#if defined(XP_UTF8_SIMD) && defined(__aarch64__)
	return xp_utf8_valid_simd(s, len);
#else
#ifdef XP_UTF8_SIMD
	if (__builtin_cpu_supports("ssse3")) {
		return xp_utf8_valid_simd(s, len);
	}
#endif
	return xp_utf8_valid_scalar(s, len);
#endif
}

#endif
