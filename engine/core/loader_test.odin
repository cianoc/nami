package core

import "core:fmt"
import "core:strings"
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
	err, msg := load_library(fixture_path("fixture"), &env, &out)
	defer delete(msg)
	testing.expect_value(t, err, Load_Error.None)
	testing.expect_value(t, msg, "")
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
	path := fixture_path("does_not_exist")
	err, msg := load_library(path, &env, &out)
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
	path := fixture_path("bad_abi")
	err, msg := load_library(path, &env, &out)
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
	path := fixture_path("no_symbol")
	err, msg := load_library(path, &env, &out)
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
	path := fixture_path("bad_cpu")
	err, msg := load_library(path, &env, &out)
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
	path := fixture_path("bad_size")
	err, msg := load_library(path, &env, &out)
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
	path := fixture_path("bad_proc")
	err, msg := load_library(path, &env, &out)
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
	path := fixture_path("bad_param")
	err, msg := load_library(path, &env, &out)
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
