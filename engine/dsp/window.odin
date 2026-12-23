package dsp

import "core:math"

// The values are the harness's kind codes (+window-kinds+ in
// lisp/measure/harness.lisp); append, never renumber.
Window :: enum u8 {
	Rect             = 0,
	Hann             = 1,
	Blackman_Harris  = 2,
	Bartlett         = 3,
	Hamming          = 4,
	Blackman         = 5,
	Blackman_Nuttall = 6,
	Sine             = 7,
	Gaussian         = 8, // param: standard deviation, the half window being 6 (Csound GEN20)
	Kaiser           = 9, // param: beta
	Sinc             = 10, // param: width, the zero crossings on each side; 1 is the Lanczos window
	Tukey            = 11, // param: the tapered fraction, 0 (rect) to 1 (Hann)
}

// The largest Kaiser beta: I0 overflows a double just above 713.
KAISER_MAX_BETA :: 700

// Whether window_fill takes param for w. A window without a parameter ignores it.
window_param_ok :: proc "contextless" (w: Window, param: f64) -> bool {
	#partial switch w {
	case .Gaussian, .Sinc:
		return param > 0 && param <= max(f64)
	case .Kaiser:
		return param >= 0 && param <= KAISER_MAX_BETA
	case .Tukey:
		return param >= 0 && param <= 1
	}
	return true
}

// The modified Bessel function of the first kind, order 0, by its power
// series: every term is positive, so nothing cancels.
@(private)
bessel_i0 :: proc "contextless" (x: f64) -> f64 {
	h := x * x / 4
	sum, term := 1.0, 1.0
	for k := 1.0; term > sum * 1e-17; k += 1 {
		term *= h / (k * k)
		sum += term
	}
	return sum
}

// Fills out with a periodic window of length len(out). param is the window's
// parameter, for those that have one; it must pass window_param_ok.
window_fill :: proc "contextless" (w: Window, out: []f64, param: f64 = 0) {
	count := len(out)
	n := f64(count)
	i0_beta := bessel_i0(param) if w == .Kaiser else 1
	for t in 0 ..< count {
		p := 2 * math.PI * f64(t) / n
		// Position from the centre, -1 to 1, and distance from the nearer edge,
		// 0 to 1/2: from integers, so out[t] and out[count - t] are equal bits.
		u := f64(2 * t - count) / n
		edge := f64(min(t, count - t)) / n
		switch w {
		case .Rect:
			out[t] = 1
		case .Hann:
			out[t] = 0.5 - 0.5 * math.cos(p)
		case .Blackman_Harris:
			out[t] = 0.35875 - 0.48829 * math.cos(p) + 0.14128 * math.cos(2 * p) - 0.01168 * math.cos(3 * p)
		case .Bartlett:
			out[t] = 2 * edge
		case .Hamming:
			out[t] = 0.54 - 0.46 * math.cos(2 * math.PI * edge)
		case .Blackman:
			e := 2 * math.PI * edge
			out[t] = 0.42 - 0.5 * math.cos(e) + 0.08 * math.cos(2 * e)
		case .Blackman_Nuttall:
			e := 2 * math.PI * edge
			out[t] = 0.3635819 - 0.4891775 * math.cos(e) + 0.1365995 * math.cos(2 * e) - 0.0106411 * math.cos(3 * e)
		case .Sine:
			out[t] = math.sin(math.PI * edge)
		case .Gaussian:
			z := 6 * u / param
			out[t] = math.exp(-0.5 * z * z)
		case .Kaiser:
			out[t] = bessel_i0(param * math.sqrt(1 - u * u)) / i0_beta
		case .Sinc:
			a := math.PI * param * u
			out[t] = 1 if a == 0 else math.sin(a) / a
		case .Tukey:
			out[t] = 0.5 - 0.5 * math.cos(2 * math.PI * edge / param) if edge < param / 2 else 1
		}
	}
}
