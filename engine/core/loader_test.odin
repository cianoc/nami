package core

import "core:c"
import "core:fmt"
import "core:math"
import "core:mem"
import "core:os"
import "core:strings"
import "core:sys/posix"
import "core:testing"
import "engine:abi"

fixture_path :: proc(name: string) -> string {
	return fmt.tprintf("build/fixtures/%s.%s", name, dylib_ext())
}

test_env :: proc() -> abi.Load_Env {
	return {struct_size = size_of(abi.Load_Env), sample_rate = 48000, block_size = 64}
}

@(test)
test_load_fixture :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	err, msg := load_library(fixture_path("fixture"), &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.None)
	testing.expect_value(t, msg, "")
	testing.expect_value(t, len(failed), 0)
	testing.expect_value(t, len(out), 2)
	if len(out) == 2 {
		testing.expect_value(t, string(out[0].desc.name), "fixture_level")
		testing.expect_value(t, string(out[1].desc.name), "fixture_ramp")
		testing.expect(t, out[0].lib == out[1].lib)
		testing.expect(t, out[0].lib != nil)
	}
	if len(out) > 0 {free(out[0].lib)} // library is never closed; only the bookkeeping is freed
	for d in out {
		free(d.shared)
		free(d)
	}
}

@(test)
test_load_missing_file :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("does_not_exist")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.Open_Failed)
	testing.expect(t, strings.contains(msg, path))
	testing.expect_value(t, len(out), 0)
}

@(test)
test_load_bad_abi :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("bad_abi")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.Abi_Mismatch)
	testing.expect(t, strings.contains(msg, "99"))
	testing.expect(t, strings.contains(msg, path))
	testing.expect(t, strings.contains(msg, "bad_abi"))
	testing.expect_value(t, len(out), 0)
}

@(test)
test_load_missing_symbol :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("no_symbol")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.No_Descriptors)
	testing.expect(t, strings.contains(msg, path))
	testing.expect_value(t, len(out), 0)
}

@(test)
test_load_cpu_features :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("bad_cpu")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.Cpu_Features_Missing)
	testing.expect(t, strings.contains(msg, path))
	testing.expect(t, strings.contains(msg, "bad_cpu"))
	testing.expect_value(t, len(out), 0)
}

@(test)
test_load_struct_too_small :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("bad_size")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.Struct_Too_Small)
	testing.expect(t, strings.contains(msg, path))
	testing.expect_value(t, len(out), 0)
}

@(test)
test_load_missing_proc :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("bad_proc")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.Missing_Proc)
	testing.expect(t, strings.contains(msg, path))
	testing.expect(t, strings.contains(msg, "bad_proc"))
	testing.expect(t, strings.contains(msg, "reset"))
	testing.expect_value(t, len(out), 0)
}

@(test)
test_load_bad_param :: proc(t: ^testing.T) {
	env := test_env()
	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	path := fixture_path("bad_param")
	err, msg := load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.Bad_Param)
	testing.expect(t, strings.contains(msg, path), msg)
	testing.expect(t, strings.contains(msg, "synthdef 'bad_param'"), msg)
	testing.expect(t, strings.contains(msg, "array parameter huge (index 1) has max_length 1025, outside 1 to 1024"), msg)
	testing.expect_value(t, len(out), 0)
}

@(test)
test_param_desc_problem :: proc(t: ^testing.T) {
	Case :: struct {
		p:    abi.Param_Desc,
		want: string,
	}
	cases := [?]Case {
		{{name = "ok", kind = abi.PARAM_ARRAY, max_length = 1}, ""},
		{{name = "ok", kind = abi.PARAM_ARRAY, max_length = abi.MAX_ARRAY_LENGTH}, ""},
		{{name = "ok", kind = abi.PARAM_ENUM}, ""},
		{{name = "k", kind = 5}, "parameter k (index 0) has unknown kind 5"},
		{{name = "z", kind = abi.PARAM_ARRAY, max_length = 0}, "array parameter z (index 0) has max_length 0, outside 1 to 1024"},
		{{name = "n", kind = abi.PARAM_ARRAY, max_length = -3}, "array parameter n (index 0) has max_length -3, outside 1 to 1024"},
		{{name = "s", kind = abi.PARAM_INT, max_length = 4}, "parameter s (index 0) is not an array but has max_length 4"},
	}
	for c in cases {
		p := c.p
		d := abi.Synth_Desc{num_params = 1, params = &p}
		got := param_desc_problem(&d)
		defer delete(got)
		testing.expect_value(t, got, c.want)
	}
}

// Whether this process has the library at `path` open (RTLD_NOLOAD, which
// core:sys/posix lacks, opens nothing).
library_is_open :: proc(path: string) -> bool {
	RTLD_NOLOAD: c.int = 0x10 when ODIN_OS == .Darwin else 0x4
	handle := posix.dlopen(fmt.ctprintf("%s", path), transmute(posix.RTLD_Flags)RTLD_NOLOAD + {.NOW})
	if handle == nil {return false}
	posix.dlclose(handle)
	return true
}

FAILING_CHECK_22050 :: "unstable at 22050 Hz (needs 40000, ~)"

// load-check-shared-library: a def whose check fails is reported and freed;
// the library's other def loads as usual, and closing it closes the library.
// The tracking allocator finds a leak or a double free of any of it.
@(test)
test_load_check_shared_library :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	// A copy, which no other test has open.
	path := fmt.tprintf("build/test-load-check.%s", dylib_ext())
	data, read_err := os.read_entire_file(fixture_path("failing_check"), context.allocator)
	defer delete(data)
	if !testing.expect_value(t, read_err, nil) {return}
	if !testing.expect_value(t, os.write_entire_file(path, data), nil) {return}
	defer os.remove(path)

	out: [dynamic]^Loaded_Def
	defer delete(out)
	failed: [dynamic]Failed_Check
	defer delete_failed_checks(&failed)
	env := test_env()
	env.sample_rate = 22050
	err, msg := load_library(path, &env, &out, &failed)
	testing.expect_value(t, err, Load_Error.None)
	testing.expect_value(t, msg, "")
	testing.expect(t, !env.failed, "the caller's env was written")
	if !testing.expect_value(t, len(failed), 1) || !testing.expect_value(t, len(out), 1) {return}
	testing.expect_value(t, failed[0].name, "failing_check")
	testing.expect_value(t, failed[0].message, FAILING_CHECK_22050)
	testing.expect_value(t, string(out[0].desc.name), "steady")
	testing.expect(t, library_is_open(path))

	// Again with steady known: the failing def was the only one to load, so
	// this open leaves nothing behind, and steady's library stays open.
	known := make(map[string]^Loaded_Def)
	defer delete(known)
	known["steady"] = out[0]
	err, msg = load_library(path, &env, &out, &failed, known)
	testing.expect_value(t, err, Load_Error.None)
	testing.expect_value(t, len(failed), 2)
	if testing.expect_value(t, len(out), 2) {testing.expect(t, out[1] == out[0])}
	testing.expect(t, library_is_open(path))

	testing.expect(t, unload_def(out[0]), "the library's only def was unloaded, the library not closed")
	testing.expect(t, !library_is_open(path))
	clear(&out)

	// A library with no def left is closed. (steady "known", from another library.)
	other := Loaded_Def{}
	known["steady"] = &other
	err, msg = load_library(path, &env, &out, &failed, known)
	testing.expect_value(t, err, Load_Error.None)
	testing.expect(t, !library_is_open(path), "a library with no def left is still open")
	// The messages outlive the library.
	if testing.expect_value(t, len(failed), 3) {
		testing.expect_value(t, failed[2].name, "failing_check")
		testing.expect_value(t, failed[2].message, FAILING_CHECK_22050)
	}
	clear(&out)

	// At 48 kHz the check holds: both load.
	env.sample_rate = 48000
	err, msg = load_library(path, &env, &out, &failed)
	testing.expect_value(t, err, Load_Error.None)
	testing.expect_value(t, len(failed), 3)
	if !testing.expect_value(t, len(out), 2) {return}
	testing.expect_value(t, string(out[0].desc.name), "failing_check")
	testing.expect_value(t, string(out[1].desc.name), "steady")
	testing.expect(t, !unload_def(out[0]))
	testing.expect(t, unload_def(out[1]))
	testing.expect(t, !library_is_open(path))
}

@(test)
test_check_message_format :: proc(t: ^testing.T) {
	Case :: struct {
		control: cstring,
		args:    []f64,
		want:    string,
	}
	nan, inf := math.nan_f64(), math.inf_f64(1)
	cases := [?]Case {
		{"rate ~A", {22050}, "rate 22050"},
		{"~A", {0.015419501}, "0.0154195"},
		{"~A ~A ~A", {nan, inf, -inf}, "NaN +Inf -Inf"},
		{"100~~ of ~A~~~A", {1, 2}, "100~ of 1~2"},
		{"~~A", {1}, "~A"},
		{"~A ~A ~A", {-3, 0, math.copy_sign(f64(0), -1)}, "-3 0 0"},
		// Integers are whole numbers below 1e15; the rest is %.6g.
		{"~A ~A", {999_999_999_999_999, -999_999_999_999_999}, "999999999999999 -999999999999999"},
		{"~A ~A ~A", {1e15, -1e15, 1.5e300}, "1e+15 -1e+15 1.5e+300"},
		{"~A ~A ~A", {-2.5, 1234567.8, 1.5e-7}, "-2.5 1.23457e+06 1.5e-07"},
		{"no arguments", {}, "no arguments"},
		{"", {}, ""},
		{"~A~A~A~A~A~A~A~A", {1, 2, 3, 4, 5, 6, 7, 8}, "12345678"},
		// What the compiler never emits is kept as it is, and reads nothing.
		{"~A ~A ~B ~", {1}, "1 ~A ~B ~"},
	}
	for c in cases {
		got := format_check_message(c.control, c.args)
		defer delete(got)
		testing.expect_value(t, got, c.want)
	}
}
