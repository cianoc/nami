package dsp

import "core:math"
import "core:testing"

// Deterministic xorshift input in [-1, 1).
fill_random :: proc(x: []f64, seed: u64) {
	s := seed
	for i in 0 ..< len(x) {
		s ~= s << 13
		s ~= s >> 7
		s ~= s << 17
		x[i] = f64(s >> 11) / f64(u64(1) << 52) - 1
	}
}

@(test)
test_fft_matches_dft :: proc(t: ^testing.T) {
	for n in ([]int{2, 8, 64, 1024}) {
		x := make([]f64, n)
		re := make([]f64, n / 2 + 1)
		im := make([]f64, n / 2 + 1)
		work := make([]f64, 2 * n)
		defer delete(x)
		defer delete(re)
		defer delete(im)
		defer delete(work)
		fill_random(x, 12345 + u64(n))
		testing.expect(t, fft_real(n, x, re, im, work), "fft_real returned false")
		for k in 0 ..= n / 2 {
			sr, si: f64
			for j in 0 ..< n {
				a := -2 * math.PI * f64(k) * f64(j) / f64(n)
				sr += x[j] * math.cos(a)
				si += x[j] * math.sin(a)
			}
			tol := 1e-9 * f64(n)
			testing.expectf(t, abs(re[k] - sr) < tol && abs(im[k] - si) < tol, "n=%d bin %d: got (%v,%v) want (%v,%v)", n, k, re[k], im[k], sr, si)
		}
	}
}

@(test)
test_fft_roundtrip :: proc(t: ^testing.T) {
	n :: 4096
	x := make([]f64, n)
	y := make([]f64, n)
	re := make([]f64, n / 2 + 1)
	im := make([]f64, n / 2 + 1)
	work := make([]f64, 2 * n)
	defer delete(x)
	defer delete(y)
	defer delete(re)
	defer delete(im)
	defer delete(work)
	fill_random(x, 99)
	testing.expect(t, fft_real(n, x, re, im, work))
	testing.expect(t, ifft_real(n, re, im, y, work))
	for i in 0 ..< n {
		testing.expectf(t, abs(x[i] - y[i]) < 1e-12, "sample %d: %v vs %v", i, x[i], y[i])
	}
}

@(test)
test_bin_sine :: proc(t: ^testing.T) {
	n :: 1024
	x := make([]f64, n)
	re := make([]f64, n / 2 + 1)
	im := make([]f64, n / 2 + 1)
	work := make([]f64, 2 * n)
	defer delete(x)
	defer delete(re)
	defer delete(im)
	defer delete(work)
	for i in 0 ..< n {
		x[i] = math.sin(2 * math.PI * 10 * f64(i) / n)
	}
	testing.expect(t, fft_real(n, x, re, im, work))
	for k in 0 ..= n / 2 {
		m := math.sqrt(re[k] * re[k] + im[k] * im[k])
		if k == 10 {
			testing.expectf(t, abs(m - 512) < 1e-9, "bin 10 magnitude %v", m)
		} else {
			testing.expectf(t, m < 1e-9, "bin %d magnitude %v", k, m)
		}
	}
}

@(test)
test_windows :: proc(t: ^testing.T) {
	n :: 256
	w := make([]f64, n)
	defer delete(w)
	window_fill(.Hann, w)
	sum: f64
	for v in w {sum += v}
	testing.expectf(t, abs(sum - n / 2) < 1e-9, "hann sum %v", sum)
	window_fill(.Blackman_Harris, w)
	testing.expectf(t, abs(w[0] - (0.35875 - 0.48829 + 0.14128 - 0.01168)) < 1e-15, "bh[0] %v", w[0])
	window_fill(.Rect, w)
	testing.expect(t, w[0] == 1 && w[n - 1] == 1)

	// Bad n is rejected.
	a := make([]f64, 16)
	b := make([]f64, 16)
	c := make([]f64, 16)
	d := make([]f64, 48)
	defer delete(a)
	defer delete(b)
	defer delete(c)
	defer delete(d)
	testing.expect(t, !fft_real(6, a, b, c, d), "n=6 accepted")
	testing.expect(t, !fft_real(1, a, b, c, d), "n=1 accepted")
	testing.expect(t, !fft_real(0, a, b, c, d), "n=0 accepted")
	testing.expect(t, !fft_real(1 << 25, a, b, c, d), "n=2^25 accepted")
	testing.expect(t, !fft_real(16, a[:8], b, c, d), "short x accepted")
	testing.expect(t, !fft_real(16, a, b[:8], c, d), "short re accepted")
	testing.expect(t, !fft_real(16, a, b, c, d[:31]), "short work accepted")
	testing.expect(t, !ifft_real(6, b, c, a, d), "ifft n=6 accepted")
}

// I0(x) as (1/pi) * the integral of exp(x cos a) over 0..pi, independent of
// bessel_i0's series. The trapezoid rule converges exponentially here.
@(private = "file")
i0_integral :: proc(x: f64) -> f64 {
	M :: 256
	sum := (math.exp(x) + math.exp(-x)) / 2
	for k in 1 ..< M {sum += math.exp(x * math.cos(math.PI * f64(k) / M))}
	return sum / M
}

@(private = "file")
Window_Case :: struct {
	w:     Window,
	param: f64,
}

@(private = "file")
WINDOW_CASES := [?]Window_Case {
	{.Bartlett, 0}, {.Hamming, 0}, {.Blackman, 0}, {.Blackman_Nuttall, 0}, {.Sine, 0},
	{.Gaussian, 2}, {.Gaussian, 0.7},
	{.Kaiser, 0}, {.Kaiser, 6}, {.Kaiser, 3 * math.PI}, {.Kaiser, 30},
	{.Sinc, 1}, {.Sinc, 3}, {.Sinc, 1.5},
	{.Tukey, 0}, {.Tukey, 0.25}, {.Tukey, 0.3}, {.Tukey, 1},
}

// The published formulas at x = t/n, in 0..1.
@(private = "file")
window_formula :: proc(c: Window_Case, x: f64) -> f64 {
	cx :: proc(k, x: f64) -> f64 {return math.cos(2 * math.PI * k * x)}
	a := c.param
	#partial switch c.w {
	case .Bartlett:
		return 1 - abs(2 * x - 1)
	case .Hamming:
		return 0.54 - 0.46 * cx(1, x)
	case .Blackman:
		return 0.42 - 0.5 * cx(1, x) + 0.08 * cx(2, x)
	case .Blackman_Nuttall:
		return 0.3635819 - 0.4891775 * cx(1, x) + 0.1365995 * cx(2, x) - 0.0106411 * cx(3, x)
	case .Sine:
		return math.sin(math.PI * x)
	case .Gaussian:
		// Csound GEN20: 12 (x - 1/2) is the abscissa, a the standard deviation.
		z := 12 * (x - 0.5)
		return math.exp(-z * z / (2 * a * a))
	case .Kaiser:
		r := 2 * x - 1
		return i0_integral(a * math.sqrt(1 - r * r)) / i0_integral(a)
	case .Sinc:
		z := 2 * math.PI * a * (x - 0.5)
		return 1 if z == 0 else math.sin(z) / z
	case .Tukey:
		if x < a / 2 {return 0.5 * (1 + math.cos(math.PI * (2 * x / a - 1)))}
		if x > 1 - a / 2 {return 0.5 * (1 + math.cos(math.PI * (2 * x / a - 2 / a + 1)))}
		return 1
	}
	return math.nan_f64()
}

@(test)
test_window_formulas :: proc(t: ^testing.T) {
	for c in WINDOW_CASES {
		for n in ([]int{1, 2, 15, 16, 255, 1024}) {
			w := make([]f64, n)
			defer delete(w)
			window_fill(c.w, w, c.param)
			for v, i in w {
				want := window_formula(c, f64(i) / f64(n))
				if !(abs(v - want) <= 1e-13) {
					testing.expectf(t, false, "%v %v n %d [%d]: %v, formula %v", c.w, c.param, n, i, v, want)
					break
				}
			}
		}
	}
}

// w[i] and w[n - i] are the same bits, and an even n has its peak, 1, at n/2.
@(test)
test_window_symmetry_and_peak :: proc(t: ^testing.T) {
	for c in WINDOW_CASES {
		for n in ([]int{15, 16, 255, 1024}) {
			w := make([]f64, n)
			defer delete(w)
			window_fill(c.w, w, c.param)
			for i in 1 ..< n {
				testing.expectf(t, w[i] == w[n - i], "%v %v n %d: [%d] %v, [%d] %v", c.w, c.param, n, i, w[i], n - i, w[n - i])
			}
			if n % 2 == 0 {
				testing.expectf(t, abs(w[n / 2] - 1) <= 1e-15, "%v %v n %d: peak %v", c.w, c.param, n, w[n / 2])
				for v in w {testing.expectf(t, v <= w[n / 2], "%v %v n %d: %v above the peak", c.w, c.param, n, v)}
			}
		}
	}
}

// Sums with a closed form: a periodic cosine-sum window's is its constant
// term times n, Bartlett's n/2 for even n, Tukey's n (1 - a/2) when each
// taper, n a/2, is a whole number of samples.
@(test)
test_window_sums :: proc(t: ^testing.T) {
	n :: 256
	cases := []struct {
		using c: Window_Case,
		sum:     f64,
	} {
		{{.Bartlett, 0}, 0.5 * n},
		{{.Hamming, 0}, 0.54 * n},
		{{.Blackman, 0}, 0.42 * n},
		{{.Blackman_Nuttall, 0}, 0.3635819 * n},
		{{.Tukey, 0}, n},
		{{.Tukey, 0.25}, 0.875 * n},
		{{.Tukey, 1}, 0.5 * n},
	}
	for c in cases {
		w := make([]f64, n)
		defer delete(w)
		window_fill(c.w, w, c.param)
		sum: f64
		for v in w {sum += v}
		testing.expectf(t, abs(sum - c.sum) < 1e-9, "%v %v: sum %v, expected %v", c.w, c.param, sum, c.sum)
	}
}

// Tukey 0 and Kaiser 0 are rect; Tukey 1 is Hann.
@(test)
test_window_special_cases :: proc(t: ^testing.T) {
	n :: 256
	w, hann: [n]f64
	window_fill(.Tukey, w[:], 0)
	for v in w {testing.expect_value(t, v, 1.0)}
	window_fill(.Kaiser, w[:], 0)
	for v in w {testing.expect_value(t, v, 1.0)}
	window_fill(.Hann, hann[:])
	window_fill(.Tukey, w[:], 1)
	for v, i in w {testing.expectf(t, abs(v - hann[i]) <= 1e-15, "[%d] %v, hann %v", i, v, hann[i])}
}
