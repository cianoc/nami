package dsp

import "core:math"

MAX_FFT_LOG2 :: 24

@(private)
valid_n :: proc "contextless" (n: int) -> bool {
	return n >= 2 && n <= 1 << MAX_FFT_LOG2 && n & (n - 1) == 0
}

// The sine of a twiddle's angle. Never inlined: an optimised build would merge
// the sin and cos calls of one angle into macOS's __sincos_stret, whose sine
// differs from sin's in the last bit at some angles (1 of the 512 of size 1024),
// so results would depend on the optimisation level.
@(private)
twiddle_sin :: #force_no_inline proc "contextless" (a: f64) -> f64 {
	return math.sin(a)
}

// In-place iterative radix-2 complex FFT of m points held as separate re/im
// slices. sign = -1 forward, +1 inverse (unscaled). Twiddles are computed
// directly per stage index, so there is no recurrence error and no table.
@(private)
cfft :: proc "contextless" (m: int, re, im: []f64, sign: f64) {
	// Bit-reversal permutation.
	j := 0
	for i in 1 ..< m {
		bit := m >> 1
		for ; j & bit != 0; bit >>= 1 {
			j ~= bit
		}
		j ~= bit
		if i < j {
			re[i], re[j] = re[j], re[i]
			im[i], im[j] = im[j], im[i]
		}
	}
	for size := 2; size <= m; size <<= 1 {
		half := size >> 1
		for k in 0 ..< half {
			a := sign * 2 * math.PI * f64(k) / f64(size)
			wr, wi := math.cos(a), twiddle_sin(a)
			for s := k; s < m; s += size {
				u := s + half
				tr := re[u] * wr - im[u] * wi
				ti := re[u] * wi + im[u] * wr
				re[u] = re[s] - tr
				im[u] = im[s] - ti
				re[s] += tr
				im[s] += ti
			}
		}
	}
}

// Forward real FFT, unnormalised: X[k] = sum x[t] e^(-2 pi i k t / n), k = 0..n/2.
// x: n samples; re, im: n/2+1 bins each; work: 2n scratch.
fft_real :: proc "contextless" (n: int, x: []f64, re: []f64, im: []f64, work: []f64) -> bool {
	if !valid_n(n) || len(x) < n || len(re) < n / 2 + 1 || len(im) < n / 2 + 1 || len(work) < 2 * n {
		return false
	}
	m := n / 2
	zr := work[:m]
	zi := work[m:n]
	for t in 0 ..< m {
		zr[t] = x[2 * t]
		zi[t] = x[2 * t + 1]
	}
	cfft(m, zr, zi, -1)
	for k in 0 ..= m {
		ar, ai := zr[k % m], zi[k % m]
		br, bi := zr[(m - k) % m], -zi[(m - k) % m] // conj(Z[m-k])
		er, ei := 0.5 * (ar + br), 0.5 * (ai + bi)
		// o = (a - b) / (2i)
		dr, di := 0.5 * (ar - br), 0.5 * (ai - bi)
		or_, oi := di, -dr
		a := -2 * math.PI * f64(k) / f64(n)
		wr, wi := math.cos(a), twiddle_sin(a)
		re[k] = er + or_ * wr - oi * wi
		im[k] = ei + or_ * wi + oi * wr
	}
	return true
}

// Inverse of fft_real, scaled by 1/n. re, im: n/2+1 bins; x: n samples; work: 2n scratch.
// im[0] and im[n/2] are ignored: a real signal's spectrum is real there.
ifft_real :: proc "contextless" (n: int, re: []f64, im: []f64, x: []f64, work: []f64) -> bool {
	if !valid_n(n) || len(x) < n || len(re) < n / 2 + 1 || len(im) < n / 2 + 1 || len(work) < 2 * n {
		return false
	}
	m := n / 2
	zr := work[:m]
	zi := work[m:n]
	for k in 0 ..< m {
		ar, ai := re[k], im[k]
		br, bi := re[m - k], -im[m - k] // conj(X[m-k]) = X[k+m]
		if k == 0 {ai, bi = 0, 0}
		er, ei := 0.5 * (ar + br), 0.5 * (ai + bi)
		dr, di := 0.5 * (ar - br), 0.5 * (ai - bi)
		a := 2 * math.PI * f64(k) / f64(n)
		wr, wi := math.cos(a), twiddle_sin(a)
		or_ := dr * wr - di * wi
		oi := dr * wi + di * wr
		// Z = E + i*O
		zr[k] = er - oi
		zi[k] = ei + or_
	}
	cfft(m, zr, zi, 1)
	s := 1 / f64(m)
	for t in 0 ..< m {
		x[2 * t] = zr[t] * s
		x[2 * t + 1] = zi[t] * s
	}
	return true
}
