// Floating-point environment: flush-to-zero and trap masks for the calling
// thread.
//
// arm64:  FPCR.FZ (bit 24) flushes subnormal results and inputs to zero.
//         FPCR.IOE, DZE, OFE (bits 8, 9, 10) enable the invalid,
//         divide-by-zero and overflow traps; clearing them masks the traps.
// x86-64: MXCSR.FTZ (bit 15) flushes subnormal results, MXCSR.DAZ (bit 6)
//         treats subnormal inputs as zero. MXCSR.IM, ZM, OM (bits 7, 9, 10)
//         mask the invalid, divide-by-zero and overflow traps when set.
//         (The x86-64 path is compiled and run by CI on Linux amd64.)
//
// nami_fp_enable_ftz and nami_fp_disable_ftz change only the flush-to-zero
// bits; the rest of the environment (rounding mode, trap masks) is kept, so
// SBCL's masked or unmasked traps are untouched. The _masked variants also
// mask the three traps SBCL enables (invalid, divide-by-zero, overflow), so
// synthdef code called from Lisp computes NaN and infinity as values, as it
// does in the engine. nami_fp_restore puts back the whole saved register,
// trap masks included.

#include <stdint.h>

#if defined(__aarch64__)

#define NAMI_FTZ_BITS (UINT64_C(1) << 24)

// Masks the invalid, divide-by-zero and overflow traps in env.
static inline uint64_t nami_mask_traps(uint64_t env) {
	return env & ~((UINT64_C(1) << 8) | (UINT64_C(1) << 9) | (UINT64_C(1) << 10));
}
// Enables (unmasks) the same three traps in env.
static inline uint64_t nami_unmask_traps(uint64_t env) {
	return env | (UINT64_C(1) << 8) | (UINT64_C(1) << 9) | (UINT64_C(1) << 10);
}

static inline uint64_t nami_read_env(void) {
	uint64_t v;
	__asm__ volatile("mrs %0, fpcr" : "=r"(v));
	return v;
}
static inline void nami_write_env(uint64_t v) {
	__asm__ volatile("msr fpcr, %0\n\tisb" : : "r"(v));
}

#elif defined(__x86_64__) || defined(_M_X64)

#include <xmmintrin.h>

#define NAMI_FTZ_BITS ((UINT64_C(1) << 15) | (UINT64_C(1) << 6))

// Masks the invalid, divide-by-zero and overflow traps in env.
static inline uint64_t nami_mask_traps(uint64_t env) {
	return env | (UINT64_C(1) << 7) | (UINT64_C(1) << 9) | (UINT64_C(1) << 10);
}
// Enables (unmasks) the same three traps in env.
static inline uint64_t nami_unmask_traps(uint64_t env) {
	return env & ~((UINT64_C(1) << 7) | (UINT64_C(1) << 9) | (UINT64_C(1) << 10));
}

static inline uint64_t nami_read_env(void) { return _mm_getcsr(); }
static inline void nami_write_env(uint64_t v) { _mm_setcsr((unsigned int)v); }

#else
#error "nami fpenv: unsupported architecture (arm64 and x86-64 only)"
#endif

// Sets flush-to-zero (and denormals-are-zero on x86-64); returns the previous
// mode for nami_fp_restore.
uint64_t nami_fp_enable_ftz(void) {
	uint64_t old = nami_read_env();
	if ((old & NAMI_FTZ_BITS) != NAMI_FTZ_BITS) nami_write_env(old | NAMI_FTZ_BITS);
	return old;
}

// Clears flush-to-zero (and denormals-are-zero on x86-64); returns the previous
// mode for nami_fp_restore. Everything else in the environment is kept.
uint64_t nami_fp_disable_ftz(void) {
	uint64_t old = nami_read_env();
	if ((old & NAMI_FTZ_BITS) != 0) nami_write_env(old & ~NAMI_FTZ_BITS);
	return old;
}

// As nami_fp_enable_ftz, and also masks the invalid, divide-by-zero and
// overflow traps; returns the previous environment for nami_fp_restore.
uint64_t nami_fp_enable_ftz_masked(void) {
	uint64_t old = nami_read_env();
	uint64_t env = nami_mask_traps(old | NAMI_FTZ_BITS);
	if (env != old) nami_write_env(env);
	return old;
}

// As nami_fp_disable_ftz, and also masks the invalid, divide-by-zero and
// overflow traps; returns the previous environment for nami_fp_restore.
uint64_t nami_fp_disable_ftz_masked(void) {
	uint64_t old = nami_read_env();
	uint64_t env = nami_mask_traps(old & ~NAMI_FTZ_BITS);
	if (env != old) nami_write_env(env);
	return old;
}

// Restores an environment returned by any of the calls here: the whole
// register, so flush-to-zero and the trap masks both return to what they were.
void nami_fp_restore(uint64_t old) {
	if (nami_read_env() != old) nami_write_env(old);
}

// 1 if the calling thread flushes subnormals to zero (all of the mode's bits set).
int nami_fp_ftz_enabled(void) {
	return (nami_read_env() & NAMI_FTZ_BITS) == NAMI_FTZ_BITS;
}

// The calling thread's environment register (arm64 FPCR, x86-64 MXCSR), for tests.
uint64_t nami_fp_read_env(void) {
	return nami_read_env();
}

// For tests: enables the invalid, divide-by-zero and overflow traps, as SBCL
// does; returns the previous environment for nami_fp_restore.
uint64_t nami_fp_unmask_traps(void) {
	uint64_t old = nami_read_env();
	uint64_t env = nami_unmask_traps(old);
	if (env != old) nami_write_env(env);
	return old;
}

// 1 if the invalid, divide-by-zero and overflow traps are all masked.
int nami_fp_traps_masked(void) {
	uint64_t env = nami_read_env();
	return nami_mask_traps(env) == env;
}
