/* Reference values for white-noise (lisp/measure/signals.lisp) and the
 * seeded random ugens (lisp/src/compiler/ugen-library-random.lisp).
 *
 * splitmix64 and xoshiro256** are David Blackman's and Sebastiano Vigna's
 * public-domain (CC0) reference implementations (https://prng.di.unimi.it/),
 * transcribed here. A generator seeded with SEED takes its four state words
 * from four splitmix64 outputs starting at SEED; each output u maps to
 * (u >> 11) * 2^-53 * 2 - 1.
 *
 *   xoshiro-ref                         the first three values of seed 1
 *   xoshiro-ref bits SEED N             the first N values of SEED: bits (hex) and value
 *   xoshiro-ref node GLOBAL ID          the node seed: splitmix64 once of
 *                                       GLOBAL ^ (ID * 0x9e3779b97f4a7c15)
 *   xoshiro-ref dust SEED DENSITY SR N  how many of the first N draws of SEED have
 *                                       (u >> 11) * 2^-53 < DENSITY / SR (dust's impulses)
 *
 * Numbers are decimal or 0x hex (u64). Regenerate:
 *   cc -O1 -o "$TMPDIR/xoshiro-ref" tools/xoshiro-ref.c && "$TMPDIR/xoshiro-ref"
 */
#include <inttypes.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

static uint64_t sm_x; /* the state of the generator */

static uint64_t splitmix64_next(void) {
	uint64_t z = (sm_x += 0x9e3779b97f4a7c15);
	z = (z ^ (z >> 30)) * 0xbf58476d1ce4e5b9;
	z = (z ^ (z >> 27)) * 0x94d049bb133111eb;
	return z ^ (z >> 31);
}

static uint64_t s[4];

static inline uint64_t rotl(const uint64_t x, int k) {
	return (x << k) | (x >> (64 - k));
}

static uint64_t next(void) {
	const uint64_t result = rotl(s[1] * 5, 7) * 9;
	const uint64_t t = s[1] << 17;
	s[2] ^= s[0];
	s[3] ^= s[1];
	s[1] ^= s[2];
	s[0] ^= s[3];
	s[2] ^= t;
	s[3] = rotl(s[3], 45);
	return result;
}

static void seed_with(uint64_t seed) {
	sm_x = seed;
	for (int i = 0; i < 4; i++) s[i] = splitmix64_next();
}

static double unit(uint64_t u) { /* [0, 1) */
	return (double)(u >> 11) * (1.0 / 9007199254740992.0);
}

static uint64_t arg_u64(const char *a) { return strtoull(a, NULL, 0); }

int main(int argc, char **argv) {
	if (argc == 1) {
		seed_with(1);
		for (int i = 0; i < 3; i++) printf("%.17g\n", unit(next()) * 2.0 - 1.0);
		return 0;
	}
	if (argc == 4 && strcmp(argv[1], "bits") == 0) {
		seed_with(arg_u64(argv[2]));
		long n = strtol(argv[3], NULL, 10);
		for (long i = 0; i < n; i++) {
			double v = unit(next()) * 2.0 - 1.0;
			uint64_t b;
			memcpy(&b, &v, 8);
			printf("#x%016" PRIX64 " %.17g\n", b, v);
		}
		return 0;
	}
	if (argc == 4 && strcmp(argv[1], "node") == 0) {
		sm_x = arg_u64(argv[2]) ^ (arg_u64(argv[3]) * 0x9e3779b97f4a7c15);
		printf("%" PRIu64 "\n", splitmix64_next());
		return 0;
	}
	if (argc == 6 && strcmp(argv[1], "dust") == 0) {
		seed_with(arg_u64(argv[2]));
		double thresh = strtod(argv[3], NULL) / strtod(argv[4], NULL);
		long n = strtol(argv[5], NULL, 10), count = 0;
		for (long i = 0; i < n; i++)
			if (unit(next()) < thresh) count++;
		printf("%ld\n", count);
		return 0;
	}
	fprintf(stderr, "usage: see the comment at the top of tools/xoshiro-ref.c\n");
	return 2;
}
