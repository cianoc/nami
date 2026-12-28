package harness

import "core:c"
import "core:fmt"
import "core:math"
import "core:os"
import "core:sys/posix"
import "core:testing"
import "core:time"
import "engine:core"
import "engine:dsp"
import "engine:fpenv"

fixture_path :: proc() -> cstring {
	return fmt.ctprintf("build/fixtures/fixture.%s", core.dylib_ext())
}

// Index of the descriptor named `name`, or -1.
find_def :: proc(lib: rawptr, name: string) -> i32 {
	for i in 0 ..< ah_num_defs(lib) {
		info: Def_Info
		if ah_def_info(lib, i, &info) == 0 && string(info.name) == name {return i}
	}
	return -1
}

@(test)
test_harness_runs_fixture :: proc(t: ^testing.T) {
	lib := ah_open(fixture_path(), 48000, 64)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	testing.expect_value(t, ah_num_defs(lib), 2)
	def := find_def(lib, "fixture_level")
	testing.expect(t, def >= 0)
	info: Def_Info
	testing.expect_value(t, ah_def_info(lib, def, &info), 0)
	testing.expect_value(t, info.num_params, 1)
	testing.expect_value(t, info.num_out, 1)
	testing.expect_value(t, string(info.params[0].name), "level")

	inst := ah_new(lib, def)
	testing.expect(t, inst != nil)
	if inst == nil {return}
	defer ah_free(inst)
	testing.expect_value(t, ah_start(inst, 0, 0, 0, nil, nil, nil, 0), 0)

	FRAMES :: 1000
	out := make([]f64, FRAMES)
	defer delete(out)
	outs := [1][^]f64{raw_data(out)}
	pos := [1]i64{300}
	param := [1]u16{0}
	val := [1]f64{0.25}
	frac := [1]f32{0}
	n := ah_run(inst, FRAMES, 64, nil, raw_data(outs[:]), 1, raw_data(pos[:]), raw_data(param[:]), nil, raw_data(val[:]), raw_data(frac[:]))
	testing.expectf(t, n == FRAMES, "ah_run returned %d: %s", n, ah_last_error())
	bad := 0
	for i in 0 ..< FRAMES {
		want := i < 300 ? 0.5 : 0.25
		if out[i] != want {bad += 1}
	}
	testing.expectf(t, bad == 0, "%d samples differ (out[299] = %v, out[300] = %v)", bad, out[299], out[300])
}

@(test)
test_harness_start_offset :: proc(t: ^testing.T) {
	lib := ah_open(fixture_path(), 48000, 64)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	inst := ah_new(lib, find_def(lib, "fixture_level"))
	testing.expect(t, inst != nil)
	if inst == nil {return}
	defer ah_free(inst)
	testing.expect_value(t, ah_start(inst, 10, 0, 0, nil, nil, nil, 0), 0)

	FRAMES :: 200
	out := make([]f64, FRAMES)
	defer delete(out)
	for &x in out {x = 99}
	outs := [1][^]f64{raw_data(out)}
	n := ah_run(inst, FRAMES, 64, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil)
	testing.expectf(t, n == FRAMES, "ah_run returned %d: %s", n, ah_last_error())
	for i in 0 ..< FRAMES {
		want := i < 10 ? 0.0 : 0.5
		if out[i] != want {
			testing.expectf(t, false, "out[%d] = %v, want %v", i, out[i], want)
			break
		}
	}
}

@(test)
test_harness_set_time :: proc(t: ^testing.T) {
	// fixture_ramp outputs its sample time; the start offset counts from the
	// first frame, wherever the counter is.
	lib := ah_open(fixture_path(), 48000, 64)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	inst := ah_new(lib, find_def(lib, "fixture_ramp"))
	testing.expect(t, inst != nil)
	if inst == nil {return}
	defer ah_free(inst)
	FRAMES :: 200
	out: [FRAMES]f64
	outs := [1][^]f64{raw_data(out[:])}
	run :: proc(t: ^testing.T, inst: rawptr, outs: [^][^]f64, first: i64) {
		n := ah_run(inst, FRAMES, 64, nil, outs, 0, nil, nil, nil, nil, nil)
		testing.expectf(t, n == FRAMES, "ah_run returned %d: %s", n, ah_last_error())
		for i in 0 ..< FRAMES {
			want := i < 10 ? 0.0 : f64(first + i64(i))
			if outs[0][i] != want {
				testing.expectf(t, false, "out[%d] = %v, want %v", i, outs[0][i], want)
				break
			}
		}
	}
	testing.expect(t, ah_set_time(nil, 0) < 0)
	testing.expect(t, ah_set_time(inst, -1) < 0, "a negative time")
	testing.expect_value(t, ah_set_time(inst, 1_000_000_001), 0)
	testing.expect_value(t, ah_start(inst, 10, 0, 0, nil, nil, nil, 0), 0)
	testing.expect_value(t, ah_set_time(inst, 5), AH_ERR_STATE)
	run(t, inst, raw_data(outs[:]), 1_000_000_001)
	testing.expect_value(t, ah_set_time(inst, 5), AH_ERR_STATE)
	// After a reset the counter is 0 again, and can be set.
	testing.expect_value(t, ah_reset(inst), 0)
	testing.expect_value(t, ah_start(inst, 10, 0, 0, nil, nil, nil, 0), 0)
	run(t, inst, raw_data(outs[:]), 0)
	testing.expect_value(t, ah_reset(inst), 0)
	testing.expect_value(t, ah_set_time(inst, 5), 0)
	// A start before the counter is refused, as one before 0 is.
	before_first :: proc(t: ^testing.T, inst: rawptr, loc := #caller_location) {
		testing.expect_value(t, ah_start(inst, 0, -0.5, 0, nil, nil, nil, 0), AH_ERR_ARG, loc = loc)
		testing.expect_value(t, string(ah_last_error()), "ah_start: start offset 0 + -0.5 is before the instance's first frame", loc = loc)
	}
	before_first(t, inst)
	testing.expect_value(t, ah_start(inst, 10, 0, 0, nil, nil, nil, 0), 0)
	run(t, inst, raw_data(outs[:]), 5)
	testing.expect_value(t, ah_reset(inst), 0)
	before_first(t, inst)
	// The largest time still renders; above it the counter could wrap.
	for bad in ([2]i64{MAX_SAMPLE_TIME + 1, max(i64)}) {
		testing.expect_value(t, ah_set_time(inst, bad), AH_ERR_ARG)
		testing.expect_value(t, string(ah_last_error()), fmt.tprintf("ah_set_time: sample time %d is above 2^62", bad))
	}
	testing.expect_value(t, MAX_SAMPLE_TIME, i64(1) << 62)
	testing.expect_value(t, ah_set_time(inst, MAX_SAMPLE_TIME), 0)
	testing.expect_value(t, ah_start(inst, 10, 0, 0, nil, nil, nil, 0), 0)
	run(t, inst, raw_data(outs[:]), MAX_SAMPLE_TIME)
}

// A library with a def whose stability check fails doesn't open: the error is
// the def's name and the check's message.
@(test)
test_harness_load_check :: proc(t: ^testing.T) {
	// Not from the temporary allocator: ah_open frees it.
	path := fmt.caprintf("build/fixtures/failing_check.%s", core.dylib_ext())
	defer delete(path)
	testing.expect(t, ah_open(path, 22050, 64) == nil)
	testing.expect_value(t, string(ah_last_error()), "failing_check: unstable at 22050 Hz (needs 40000, ~)")
	lib := ah_open(path, 48000, 64)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	testing.expect_value(t, ah_num_defs(lib), 2)
}

// Whether this process has the library at `path` open (RTLD_NOLOAD, which
// core:sys/posix lacks, opens nothing).
library_is_open :: proc(path: cstring) -> bool {
	RTLD_NOLOAD: c.int = 0x10 when ODIN_OS == .Darwin else 0x4
	handle := posix.dlopen(path, transmute(posix.RTLD_Flags)RTLD_NOLOAD + {.NOW})
	if handle == nil {return false}
	posix.dlclose(handle)
	return true
}

// A failed ah_open unloads the library's other defs, whose checks held: the
// library is closed.
@(test)
test_harness_load_check_closes_library :: proc(t: ^testing.T) {
	// A copy, which no other test has open. (ah_open frees the temporary allocator.)
	path := fmt.caprintf("build/test-harness-load-check.%s", core.dylib_ext())
	defer delete(path)
	data, read_err := os.read_entire_file(fmt.tprintf("build/fixtures/failing_check.%s", core.dylib_ext()), context.allocator)
	defer delete(data)
	if !testing.expect_value(t, read_err, nil) {return}
	if !testing.expect_value(t, os.write_entire_file(string(path), data), nil) {return}
	defer os.remove(string(path))

	testing.expect(t, ah_open(path, 22050, 64) == nil)
	testing.expect_value(t, string(ah_last_error()), "failing_check: unstable at 22050 Hz (needs 40000, ~)")
	testing.expect(t, !library_is_open(path), "a failed ah_open left the library open")
	// The same copy, when its checks hold: open until ah_close.
	lib := ah_open(path, 48000, 64)
	if !testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error()) {return}
	testing.expect(t, library_is_open(path))
	ah_close(lib)
	testing.expect(t, !library_is_open(path))
}

@(test)
test_harness_errors :: proc(t: ^testing.T) {
	testing.expect(t, ah_open("build/fixtures/does-not-exist.dylib", 48000, 64) == nil)
	testing.expect(t, len(string(ah_last_error())) > 0)
	lib := ah_open(fixture_path(), 48000, 64)
	if lib == nil {return}
	defer ah_close(lib)
	testing.expect(t, ah_new(lib, 5) == nil)
	info: Def_Info
	testing.expect(t, ah_def_info(lib, -1, &info) < 0)
	inst := ah_new(lib, 0)
	defer ah_free(inst)
	// Running before start, or with a block size that is not a power of two, is an error.
	out := make([]f64, 64)
	defer delete(out)
	outs := [1][^]f64{raw_data(out)}
	testing.expect(t, ah_run(inst, 64, 64, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil) < 0)
	ah_start(inst, 0, 0, 0, nil, nil, nil, 0)
	testing.expect(t, ah_run(inst, 64, 48, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil) < 0)
	// Unsorted events are refused.
	pos := [2]i64{20, 10}
	param := [2]u16{0, 0}
	val := [2]f64{1, 2}
	testing.expect(t, ah_run(inst, 64, 64, nil, raw_data(outs[:]), 2, raw_data(pos[:]), raw_data(param[:]), nil, raw_data(val[:]), nil) < 0)
}

@(test)
test_harness_block_size :: proc(t: ^testing.T) {
	// The block size given to ah_open is the Load_Env.block_size descriptors are loaded with.
	lib := ah_open(fixture_path(), 48000, 128)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	testing.expect_value(t, ah_block_size(lib), 128)
	testing.expect_value(t, ah_block_size(nil), 0)
	// It must be a power of two.
	testing.expect(t, ah_open(fixture_path(), 48000, 48) == nil)
	testing.expect(t, ah_open(fixture_path(), 48000, 0) == nil)
	testing.expect(t, ah_open(fixture_path(), 48000, -64) == nil)
}

@(test)
test_harness_fft_and_window :: proc(t: ^testing.T) {
	N :: 16
	x: [N]f64
	x[0] = 1
	re, im: [N / 2 + 1]f64
	testing.expect_value(t, ah_fft_real(N, raw_data(x[:]), raw_data(re[:]), raw_data(im[:])), 0)
	for k in 0 ..= N / 2 {testing.expect_value(t, re[k], 1.0)}
	testing.expect(t, ah_fft_real(12, raw_data(x[:]), raw_data(re[:]), raw_data(im[:])) < 0)
	// Back from that spectrum: the impulse, exactly.
	y: [N]f64
	testing.expect_value(t, ah_ifft_real(N, raw_data(re[:]), raw_data(im[:]), raw_data(y[:])), 0)
	for v, i in y {testing.expect_value(t, v, x[i])}
	for n in ([]i64{-2, 0, 1, 12, 1 << 25}) {
		testing.expectf(t, ah_ifft_real(n, raw_data(re[:]), raw_data(im[:]), raw_data(y[:])) < 0, "n = %d accepted", n)
	}
	testing.expect(t, ah_ifft_real(N, nil, raw_data(im[:]), raw_data(y[:])) < 0)
	testing.expect(t, ah_ifft_real(N, raw_data(re[:]), nil, raw_data(y[:])) < 0)
	testing.expect(t, ah_ifft_real(N, raw_data(re[:]), raw_data(im[:]), nil) < 0)
	w: [N]f64
	testing.expect_value(t, ah_window_fill(1, 0, N, raw_data(w[:])), 0)
	testing.expect_value(t, w[0], 0.0)
	testing.expect_value(t, w[N / 2], 1.0)
	// Unknown kinds and parameters out of range are refused, NaN and infinity included.
	testing.expect(t, ah_window_fill(12, 0, N, raw_data(w[:])) < 0)
	testing.expect(t, ah_window_fill(-1, 0, N, raw_data(w[:])) < 0)
	nan, inf := math.nan_f64(), math.inf_f64(1)
	bad := []struct {
		kind:  dsp.Window,
		param: f64,
	} {
		{.Gaussian, 0}, {.Gaussian, -1}, {.Gaussian, nan}, {.Gaussian, inf},
		{.Kaiser, -1}, {.Kaiser, 701}, {.Kaiser, nan}, {.Kaiser, inf},
		{.Sinc, 0}, {.Sinc, -1}, {.Sinc, nan}, {.Sinc, inf},
		{.Tukey, -0.1}, {.Tukey, 1.1}, {.Tukey, nan},
	}
	for b in bad {
		testing.expectf(t, ah_window_fill(i32(b.kind), b.param, N, raw_data(w[:])) < 0, "%v %v accepted", b.kind, b.param)
	}
	testing.expect_value(t, ah_window_fill(i32(dsp.Window.Kaiser), 700, N, raw_data(w[:])), 0)
	testing.expect_value(t, w[N / 2], 1.0)
}

// fp_probe outputs the smallest normal double times 0.25: +0 under FTZ, the
// subnormal 2^-1024 without.
@(private = "file")
probe_first_sample :: proc(t: ^testing.T, ftz: Maybe(i32), def: i32 = 0) -> (bits: u64, ok: bool) {
	path := fmt.ctprintf("build/fixtures/fp_probe.%s", core.dylib_ext())
	lib := ah_open(path, 48000, 64)
	if !testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error()) {return}
	defer ah_close(lib)
	inst := ah_new(lib, def)
	if !testing.expect(t, inst != nil) {return}
	defer ah_free(inst)
	if v, set := ftz.?; set {testing.expect_value(t, ah_set_ftz(inst, v), 0)}
	testing.expect_value(t, ah_start(inst, 0, 0, 0, nil, nil, nil, 0), 0)
	out: [64]f64
	outs := [1][^]f64{raw_data(out[:])}
	n := ah_run(inst, 64, 64, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil)
	if !testing.expectf(t, n == 64, "ah_run returned %d: %s", n, ah_last_error()) {return}
	for v in out {testing.expect_value(t, transmute(u64)v, transmute(u64)out[0])}
	return transmute(u64)out[0], true
}

@(test)
test_harness_ftz_default_on :: proc(t: ^testing.T) {
	testing.expect(t, !fpenv.ftz_enabled(), "FTZ is off on a fresh test thread")
	bits, ok := probe_first_sample(t, nil)
	if !ok {return}
	testing.expect_value(t, bits, u64(0))
	testing.expect(t, !fpenv.ftz_enabled(), "the caller's mode is restored after ah_run")
}

@(test)
test_harness_ftz_off_per_instance :: proc(t: ^testing.T) {
	bits, ok := probe_first_sample(t, i32(0))
	if !ok {return}
	testing.expect_value(t, bits, u64(1) << 50) // 2^-1024
	testing.expect(t, !fpenv.ftz_enabled())
	bits, ok = probe_first_sample(t, i32(1))
	if !ok {return}
	testing.expect_value(t, bits, u64(0))
}

@(test)
test_harness_ftz_off_overrides_callers :: proc(t: ^testing.T) {
	// A caller with FTZ on, running with ftz=0: subnormal output, and FTZ still on afterwards.
	old := fpenv.enable_ftz()
	defer fpenv.restore(old)
	bits, ok := probe_first_sample(t, i32(0))
	if !ok {return}
	testing.expect_value(t, bits, u64(1) << 50)
	testing.expect(t, fpenv.ftz_enabled(), "the caller's FTZ is still on after ah_run")
	testing.expect_value(t, ah_ftz_enabled(), i32(1))
	bits, ok = probe_first_sample(t, nil)
	if !ok {return}
	testing.expect_value(t, bits, u64(0))
	testing.expect(t, fpenv.ftz_enabled())
}

@(test)
test_harness_load_and_prepare_flush :: proc(t: ^testing.T) {
	// load and prepare compute 2^-1024 * ... and store it; with FTZ it is +0.
	// (def 1: fp_probe_load, def 2: fp_probe_prepare; the caller's mode is off.)
	testing.expect(t, !fpenv.ftz_enabled())
	for def in i32(1) ..= 2 {
		bits, ok := probe_first_sample(t, nil, def)
		if !ok {return}
		testing.expectf(t, bits == 0, "def %d: bits %x, want +0", def, bits)
	}
	testing.expect(t, !fpenv.ftz_enabled())
}

@(test)
test_run_timed :: proc(t: ^testing.T) {
	// Blocks of 1024 frames: fixture_level writes every frame of a block, so
	// each call of process takes well over the clock's tick (about 42 ns on
	// Apple silicon) and no block time reads 0.
	BS :: 1024
	BLOCKS :: 40
	FRAMES :: BS * BLOCKS
	lib := ah_open(fixture_path(), 48000, BS)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	inst := ah_new(lib, find_def(lib, "fixture_level"))
	testing.expect(t, inst != nil)
	if inst == nil {return}
	defer ah_free(inst)
	testing.expect_value(t, ah_start(inst, 0, 0, 0, nil, nil, nil, 0), 0)

	out := make([]f64, FRAMES)
	defer delete(out)
	outs := [1][^]f64{raw_data(out)}
	block_ns: [BLOCKS]u64
	t0 := time.tick_now()
	n := ah_run_timed(inst, FRAMES, BS, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil, raw_data(block_ns[:]))
	wall := u64(time.tick_diff(t0, time.tick_now()))
	testing.expectf(t, n == FRAMES, "ah_run_timed returned %d: %s", n, ah_last_error())
	sum: u64
	for ns, i in block_ns {
		testing.expectf(t, ns > 0, "block %d: time 0", i)
		sum += ns
	}
	testing.expectf(t, sum <= wall, "block times sum to %d ns, the call took %d ns", sum, wall)
	// The output is ah_run's.
	for v, i in out {
		if v != 0.5 {
			testing.expectf(t, false, "out[%d] = %v, want 0.5", i, v)
			break
		}
	}
	// A null block_ns is refused.
	testing.expect(t, ah_run_timed(inst, BS, BS, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil, nil) < 0)
}

@(test)
test_run_grouped :: proc(t: ^testing.T) {
	// fixture_ramp outputs its sample time: after one ah_run block, grouped
	// runs continue the timeline and output exactly what ah_run gives.
	BS :: 64
	GB :: 32 // blocks per group: 2048 frames, well over the clock's tick
	GROUPS :: 20
	FRAMES :: GB * BS * GROUPS
	lib := ah_open(fixture_path(), 48000, BS)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	def := find_def(lib, "fixture_ramp")
	inst := ah_new(lib, def)
	testing.expect(t, inst != nil)
	if inst == nil {return}
	defer ah_free(inst)
	out := make([]f64, FRAMES)
	defer delete(out)
	outs := [1][^]f64{raw_data(out)}
	group_ns: [GROUPS]u64
	// Not started, or started but not yet running: refused.
	testing.expect(t, ah_run_grouped(inst, FRAMES, BS, GB, nil, raw_data(outs[:]), raw_data(group_ns[:])) < 0)
	testing.expect_value(t, ah_start(inst, 0, 0, 0, nil, nil, nil, 0), 0)
	testing.expect(t, ah_run_grouped(inst, FRAMES, BS, GB, nil, raw_data(outs[:]), raw_data(group_ns[:])) < 0)
	testing.expect_value(t, ah_run(inst, BS, BS, nil, raw_data(outs[:]), 0, nil, nil, nil, nil, nil), i32(BS))
	// Not a whole number of groups, or no group_ns: refused.
	testing.expect(t, ah_run_grouped(inst, FRAMES + BS, BS, GB, nil, raw_data(outs[:]), raw_data(group_ns[:])) < 0)
	testing.expect(t, ah_run_grouped(inst, FRAMES, BS, GB, nil, raw_data(outs[:]), nil) < 0)

	t0 := time.tick_now()
	n := ah_run_grouped(inst, FRAMES, BS, GB, nil, raw_data(outs[:]), raw_data(group_ns[:]))
	wall := u64(time.tick_diff(t0, time.tick_now()))
	testing.expectf(t, n == FRAMES, "ah_run_grouped returned %d: %s", n, ah_last_error())
	sum: u64
	for ns, g in group_ns {
		testing.expectf(t, ns > 0, "group %d: time 0", g)
		sum += ns
	}
	testing.expectf(t, sum <= wall, "group times sum to %d ns, the call took %d ns", sum, wall)
	for v, i in out {
		if v != f64(BS + i) {
			testing.expectf(t, false, "out[%d] = %v, want %v", i, v, f64(BS + i))
			break
		}
	}
}

// ah_state_equals_image calls the synthdef's state_size and shared_size: they
// run with the floating-point traps masked too, and the caller's environment
// is restored. (The descriptor's two sizes are replaced on the loaded copy.)
@(test)
test_state_equals_image_masks_traps :: proc(t: ^testing.T) {
	@(static) masked: [2]bool
	masked = {}
	lib := ah_open(fixture_path(), 48000, 64)
	if !testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error()) {return}
	defer ah_close(lib)
	inst := ah_new(lib, 0)
	if !testing.expect(t, inst != nil) {return}
	defer ah_free(inst)
	n := (^Instance)(inst)
	saved := n.def.desc
	defer n.def.desc = saved
	desc := saved^
	desc.state_size = proc "c" (sample_rate: f64) -> int {masked[0] = fpenv.traps_masked(); return 0}
	desc.shared_size = proc "c" (sample_rate: f64) -> int {masked[1] = fpenv.traps_masked(); return 0}
	n.def.desc = &desc

	old := fpenv.unmask_traps()
	before := fpenv.read_env()
	result := ah_state_equals_image(inst)
	after := fpenv.read_env()
	fpenv.restore(old)
	testing.expect_value(t, result, 1)
	testing.expect(t, masked[0], "state_size ran with the caller's traps on")
	testing.expect(t, masked[1], "shared_size ran with the caller's traps on")
	testing.expect_value(t, after, before)
}

// The image is image_size bytes; every state byte after them must be 0. An
// image larger than the state or the shared data is refused. (The descriptor
// is replaced on the loaded copy.)
@(test)
test_state_equals_image_size :: proc(t: ^testing.T) {
	lib := ah_open(fixture_path(), 48000, 64)
	if !testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error()) {return}
	defer ah_close(lib)
	inst := ah_new(lib, 0)
	if !testing.expect(t, inst != nil) {return}
	defer ah_free(inst)
	n := (^Instance)(inst)
	saved_desc, saved_state, saved_shared := n.def.desc, n.state, n.def.shared
	defer n.def.desc, n.state, n.def.shared = saved_desc, saved_state, saved_shared
	desc := saved_desc^
	desc.state_size = proc "c" (sample_rate: f64) -> int {return 48}
	desc.shared_size = proc "c" (sample_rate: f64) -> int {return 32}
	desc.image_size = 24
	n.def.desc = &desc
	state: [48]u8
	shared: [32]u8
	for i in 0 ..< 32 {shared[i] = u8(i + 1)}
	copy(state[:24], shared[:24])
	n.state, n.def.shared = &state, &shared

	testing.expect_value(t, ah_state_equals_image(inst), 1)
	for i in 0 ..< len(state) {
		state[i] ~= 0x80
		testing.expectf(t, ah_state_equals_image(inst) == 0, "state byte %d changed, and it still equals the image", i)
		state[i] ~= 0x80
	}
	for bad in ([3]int{-1, 33, 49}) { // negative; past shared; past both
		desc.image_size = bad
		testing.expect_value(t, ah_state_equals_image(inst), AH_ERR_ARG)
	}
	desc.shared_size = proc "c" (sample_rate: f64) -> int {return 64}
	testing.expect_value(t, ah_state_equals_image(inst), AH_ERR_ARG) // 49: past the state only
}

// ah_start passes its seed to `start` as Start_Args.seed (synth ABI v5): the
// seed_probe fixture keeps it in its state.
@(test)
test_harness_start_seed :: proc(t: ^testing.T) {
	path := fmt.ctprintf("build/fixtures/seed_probe.%s", core.dylib_ext())
	lib := ah_open(path, 48000, 64)
	testing.expectf(t, lib != nil, "ah_open: %s", ah_last_error())
	if lib == nil {return}
	defer ah_close(lib)
	for seed in ([3]u64{0, 12345, max(u64)}) {
		inst := ah_new(lib, 0)
		if !testing.expect(t, inst != nil) {return}
		testing.expect_value(t, ah_start(inst, 0, 0, 0, nil, nil, nil, seed), 0)
		testing.expect_value(t, (^u64)((^Instance)(inst).state)^, seed)
		ah_free(inst)
	}
}
