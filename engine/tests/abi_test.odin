package tests

import "core:fmt"
import "core:math"
import "core:strings"
import "core:testing"
import "engine:abi"
import "engine:core"

@(test)
test_event_header_is_24_bytes :: proc(t: ^testing.T) {
	testing.expect_value(t, size_of(abi.Event_Header), 24)
}

@(test)
test_struct_size_first :: proc(t: ^testing.T) {
	testing.expect_value(t, offset_of(abi.Synth_Desc, struct_size), 0)
	testing.expect_value(t, offset_of(abi.Process_Ctx, struct_size), 0)
	testing.expect_value(t, offset_of(abi.Engine_Services, struct_size), 0)
}

@(test)
test_event_header_layout :: proc(t: ^testing.T) {
	testing.expect_value(t, offset_of(abi.Event_Header, size), 0)
	testing.expect_value(t, offset_of(abi.Event_Header, type), 2)
	testing.expect_value(t, offset_of(abi.Event_Header, flags), 4)
	testing.expect_value(t, offset_of(abi.Event_Header, port), 6)
	testing.expect_value(t, offset_of(abi.Event_Header, offset), 8)
	testing.expect_value(t, offset_of(abi.Event_Header, frac), 12)
	testing.expect_value(t, offset_of(abi.Event_Header, node_id), 16)
}

// EVENT_PARAM's payload (plan 3b, array parameters): count u32 and padding
// after the header, then count f64 values; header.size = 32 + 8 * count.
// Start_Args gained counts, appended after values.
@(test)
test_param_event_and_start_args_layout :: proc(t: ^testing.T) {
	testing.expect_value(t, size_of(abi.Param_Event), 32)
	testing.expect_value(t, offset_of(abi.Param_Event, count), 24)
	testing.expect_value(t, core.param_event_size(0), 32)
	testing.expect_value(t, core.param_event_size(1), 40)
	testing.expect_value(t, core.param_event_size(16), 160)
	testing.expect_value(t, offset_of(abi.Start_Args, struct_size), 0)
	testing.expect_value(t, offset_of(abi.Start_Args, count), 8)
	testing.expect_value(t, offset_of(abi.Start_Args, indices), 16)
	testing.expect_value(t, offset_of(abi.Start_Args, values), 24)
	testing.expect_value(t, offset_of(abi.Start_Args, counts), 32)
	// v5: seed (u64), appended after counts.
	testing.expect_value(t, offset_of(abi.Start_Args, seed), offset_of(abi.Start_Args, counts) + size_of(rawptr))
	testing.expect_value(t, size_of(abi.Start_Args), offset_of(abi.Start_Args, seed) + size_of(u64))
	testing.expect_value(t, abi.MAX_ARRAY_LENGTH, 1024)
	testing.expect_value(t, core.param_event_size(abi.MAX_ARRAY_LENGTH), 32 + 8 * 1024)
}

// Synth ABI v3: Param_Desc gained kind and max_length (48 bytes, natural
// alignment). v4: EVENT_PARAM's payload is count, pad, values. v5:
// Start_Args gains the node seed. v6: Synth_Desc gains image_size and Load_Env
// the failed check.
@(test)
test_param_desc_layout :: proc(t: ^testing.T) {
	testing.expect_value(t, abi.SYNTH_ABI_VERSION, 6)
	testing.expect_value(t, offset_of(abi.Param_Desc, name), 0)
	testing.expect_value(t, offset_of(abi.Param_Desc, default_value), 8)
	testing.expect_value(t, offset_of(abi.Param_Desc, min), 16)
	testing.expect_value(t, offset_of(abi.Param_Desc, max), 24)
	testing.expect_value(t, offset_of(abi.Param_Desc, kind), 32)
	testing.expect_value(t, offset_of(abi.Param_Desc, max_length), 40)
	testing.expect_value(t, size_of(abi.Param_Desc), 48)
	testing.expect_value(t, abi.PARAM_F64, 0)
	testing.expect_value(t, abi.PARAM_INT, 1)
	testing.expect_value(t, abi.PARAM_BOOL, 2)
	testing.expect_value(t, abi.PARAM_ENUM, 3)
	testing.expect_value(t, abi.PARAM_ARRAY, 4)
}

// v6: Synth_Desc.image_size, after reset, and Load_Env's failed check, after
// block_size.
@(test)
test_image_size_and_load_env_layout :: proc(t: ^testing.T) {
	testing.expect_value(t, offset_of(abi.Synth_Desc, image_size), offset_of(abi.Synth_Desc, reset) + size_of(rawptr))
	testing.expect_value(t, size_of(abi.Synth_Desc), offset_of(abi.Synth_Desc, image_size) + size_of(int))
	testing.expect_value(t, offset_of(abi.Load_Env, struct_size), 0)
	testing.expect_value(t, offset_of(abi.Load_Env, sample_rate), 8)
	testing.expect_value(t, offset_of(abi.Load_Env, block_size), 16)
	testing.expect_value(t, offset_of(abi.Load_Env, failed), 24)
	testing.expect_value(t, size_of(abi.Load_Env{}.failed), 4)
	testing.expect_value(t, offset_of(abi.Load_Env, check_control), 32)
	testing.expect_value(t, offset_of(abi.Load_Env, num_check_args), 40)
	testing.expect_value(t, offset_of(abi.Load_Env, check_args), 48)
	testing.expect_value(t, size_of(abi.Load_Env), 48 + 8 * 8)
}

abi_fixture_path :: proc(name: string) -> string {
	return fmt.tprintf("build/fixtures/%s.%s", name, core.dylib_ext())
}

abi_test_env :: proc() -> abi.Load_Env {
	return {struct_size = size_of(abi.Load_Env), sample_rate = 48000, block_size = 64}
}

// A library built for ABI v2 is refused, and the message gives both versions.
@(test)
test_abi_v2_library_refused :: proc(t: ^testing.T) {
	env := abi_test_env()
	out: [dynamic]^core.Loaded_Def
	defer delete(out)
	failed: [dynamic]core.Failed_Check
	defer core.delete_failed_checks(&failed)
	path := abi_fixture_path("abi_v2")
	err, msg := core.load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, core.Load_Error.Abi_Mismatch)
	testing.expect(t, strings.contains(msg, "abi_version 2"), msg)
	testing.expect(t, strings.contains(msg, "engine supports 6"), msg)
	testing.expect(t, strings.contains(msg, "abi_v2"), msg)
	testing.expect_value(t, len(out), 0)
}

// A library built for ABI v3 is refused, and the message gives both versions.
@(test)
test_abi_v3_library_refused :: proc(t: ^testing.T) {
	env := abi_test_env()
	out: [dynamic]^core.Loaded_Def
	defer delete(out)
	failed: [dynamic]core.Failed_Check
	defer core.delete_failed_checks(&failed)
	path := abi_fixture_path("abi_v3")
	err, msg := core.load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, core.Load_Error.Abi_Mismatch)
	testing.expect(t, strings.contains(msg, "abi_version 3"), msg)
	testing.expect(t, strings.contains(msg, "engine supports 6"), msg)
	testing.expect(t, strings.contains(msg, "abi_v3"), msg)
	testing.expect_value(t, len(out), 0)
}

// A library built for ABI v4 is refused, and the message gives both versions.
@(test)
test_abi_v4_library_refused :: proc(t: ^testing.T) {
	env := abi_test_env()
	out: [dynamic]^core.Loaded_Def
	defer delete(out)
	failed: [dynamic]core.Failed_Check
	defer core.delete_failed_checks(&failed)
	path := abi_fixture_path("abi_v4")
	err, msg := core.load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, core.Load_Error.Abi_Mismatch)
	testing.expect(t, strings.contains(msg, "abi_version 4"), msg)
	testing.expect(t, strings.contains(msg, "engine supports 6"), msg)
	testing.expect(t, strings.contains(msg, "abi_v4"), msg)
	testing.expect_value(t, len(out), 0)
}

// A library built for ABI v5 is refused, and the message gives both versions.
@(test)
test_abi_v5_library_refused :: proc(t: ^testing.T) {
	env := abi_test_env()
	out: [dynamic]^core.Loaded_Def
	defer delete(out)
	failed: [dynamic]core.Failed_Check
	defer core.delete_failed_checks(&failed)
	path := abi_fixture_path("abi_v5")
	err, msg := core.load_library(path, &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, core.Load_Error.Abi_Mismatch)
	testing.expect(t, strings.contains(msg, "abi_version 5"), msg)
	testing.expect(t, strings.contains(msg, "engine supports 6"), msg)
	testing.expect(t, strings.contains(msg, "abi_v5"), msg)
	testing.expect_value(t, len(out), 0)
}

// A library of this version loads, and its Param_Desc kinds and lengths read back as built.
@(test)
test_abi_param_kinds :: proc(t: ^testing.T) {
	env := abi_test_env()
	out: [dynamic]^core.Loaded_Def
	defer delete(out)
	failed: [dynamic]core.Failed_Check
	defer core.delete_failed_checks(&failed)
	err, msg := core.load_library(abi_fixture_path("typed_params"), &env, &out, &failed)
	defer delete(msg)
	testing.expect_value(t, err, core.Load_Error.None)
	if len(out) != 1 {
		testing.fail_now(t, "typed_params did not load")
	}
	d := out[0].desc
	defer {
		free(out[0].lib) // the library stays open; only the bookkeeping is freed
		free(out[0].shared)
		free(out[0])
	}
	testing.expect_value(t, d.num_params, 5)
	Want :: struct {
		name:       string,
		default_value, min, max: f64,
		kind:       u32,
		max_length: int,
	}
	wants := [5]Want {
		{"freq", 440, 20, 20000, abi.PARAM_F64, 0},
		{"note", 60, 0, 127, abi.PARAM_INT, 0},
		{"gate", 0, 0, 1, abi.PARAM_BOOL, 0},
		{"wave", 1, 0, 2, abi.PARAM_ENUM, 0},
		{"freqs", 0, math.NEG_INF_F64, math.INF_F64, abi.PARAM_ARRAY, 16},
	}
	for w, i in wants {
		p := d.params[i]
		testing.expect_value(t, string(p.name), w.name)
		testing.expect_value(t, p.default_value, w.default_value)
		testing.expect_value(t, p.min, w.min)
		testing.expect_value(t, p.max, w.max)
		testing.expect_value(t, p.kind, w.kind)
		testing.expect_value(t, p.max_length, w.max_length)
	}
}
