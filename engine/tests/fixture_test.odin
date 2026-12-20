package tests

import "core:sys/posix"
import "core:testing"
import "engine:abi"

// A scalar parameter's EVENT_PARAM event: the Param_Event, count 1, then the value.
Event_Param :: struct {
	using ev: abi.Param_Event,
	value:    f64,
}

@(test)
test_fixture_descriptors :: proc(t: ^testing.T) {
	lib, descs, ok := open_fixture()
	testing.expect(t, ok, "open fixture failed (run `make fixtures` first)")
	if !ok {return}
	defer posix.dlclose(lib)

	lv := find_desc(descs, "fixture_level")
	rp := find_desc(descs, "fixture_ramp")
	testing.expect(t, lv != nil && rp != nil, "both descriptors present")
	if lv == nil || rp == nil {return}
	testing.expect_value(t, lv.struct_size, u32(size_of(abi.Synth_Desc)))
	testing.expect_value(t, lv.abi_version, u32(abi.SYNTH_ABI_VERSION))
	testing.expect_value(t, lv.num_params, 1)
	testing.expect_value(t, string(lv.params[0].name), "level")
	testing.expect_value(t, lv.params[0].default_value, 0.5)
	testing.expect_value(t, lv.num_out_ports, 1)
	testing.expect_value(t, lv.out_ports[0].bus_param, -1)
	testing.expect_value(t, rp.num_params, 0)
	testing.expect_value(t, rp.state_align, 64)
}

@(test)
test_fixture_level_process :: proc(t: ^testing.T) {
	lib, descs, ok := open_fixture()
	if !ok {testing.fail_now(t, "open fixture failed")}
	defer posix.dlclose(lib)
	d := find_desc(descs, "fixture_level")
	if d == nil {testing.fail_now(t, "fixture_level missing")}

	state: [64]f64 // >= state_size
	testing.expect(t, d.state_size(48000) <= size_of(state))
	d.prepare(&state, nil)

	out: [16]f64
	outs := [1][^]f64{raw_data(out[:])}
	ctx := abi.Process_Ctx {
		struct_size = size_of(abi.Process_Ctx),
		frames      = 8,
		outputs     = raw_data(outs[:]),
	}

	// Default level over a plain block.
	d.process(&state, nil, &ctx)
	for i in 0 ..< 8 {testing.expect_value(t, out[i], 0.5)}

	// Start args override the default.
	idx := [1]u16{0}
	val := [1]f64{0.25}
	args := abi.Start_Args {
		struct_size = size_of(abi.Start_Args),
		count       = 1,
		indices     = raw_data(idx[:]),
		values      = raw_data(val[:]),
	}
	d.start(&state, nil, &args)
	d.process(&state, nil, &ctx)
	for i in 0 ..< 8 {testing.expect_value(t, out[i], 0.25)}

	// EVENT_PARAM mid-call switches the value at its offset, and sticks.
	ev := Event_Param {
		size   = size_of(Event_Param),
		type   = abi.EVENT_PARAM,
		port   = 0,
		offset = 3,
		count  = 1,
		value  = 0.75,
	}
	testing.expect_value(t, size_of(Event_Param), 40)
	ctx.events = cast([^]u8)&ev
	ctx.num_events = 1
	d.process(&state, nil, &ctx)
	for i in 0 ..< 3 {testing.expect_value(t, out[i], 0.25)}
	for i in 3 ..< 8 {testing.expect_value(t, out[i], 0.75)}
	ctx.num_events = 0
	d.process(&state, nil, &ctx)
	for i in 0 ..< 8 {testing.expect_value(t, out[i], 0.75)}

	// Unknown event types are skipped by size.
	unk := [2]Event_Param{}
	unk[0] = {size = size_of(Event_Param), type = 0x8001, offset = 1, count = 1, value = 9}
	unk[1] = {size = size_of(Event_Param), type = abi.EVENT_PARAM, offset = 2, count = 1, value = 0.1}
	ctx.events = cast([^]u8)&unk[0]
	ctx.num_events = 2
	d.process(&state, nil, &ctx)
	for i in 0 ..< 2 {testing.expect_value(t, out[i], 0.75)}
	for i in 2 ..< 8 {testing.expect_value(t, out[i], 0.1)}

	// reset restores the default.
	d.reset(&state, nil)
	ctx.num_events = 0
	d.process(&state, nil, &ctx)
	for i in 0 ..< 8 {testing.expect_value(t, out[i], 0.5)}

	// start > 0 leaves earlier frames untouched.
	for &v in out {v = -1}
	ctx.start = 4
	ctx.frames = 4
	d.process(&state, nil, &ctx)
	for i in 0 ..< 4 {testing.expect_value(t, out[i], -1)}
	for i in 4 ..< 8 {testing.expect_value(t, out[i], 0.5)}
	testing.expect_value(t, out[8], -1)
}

@(test)
test_fixture_ramp_process :: proc(t: ^testing.T) {
	lib, descs, ok := open_fixture()
	if !ok {testing.fail_now(t, "open fixture failed")}
	defer posix.dlclose(lib)
	d := find_desc(descs, "fixture_ramp")
	if d == nil {testing.fail_now(t, "fixture_ramp missing")}

	state: [64]f64
	d.prepare(&state, nil)
	out: [16]f64
	for &v in out {v = -1}
	outs := [1][^]f64{raw_data(out[:])}
	ctx := abi.Process_Ctx {
		struct_size = size_of(abi.Process_Ctx),
		frames      = 6,
		start       = 2,
		sample_time = 1000,
		outputs     = raw_data(outs[:]),
	}
	d.process(&state, nil, &ctx)
	testing.expect_value(t, out[0], -1)
	testing.expect_value(t, out[1], -1)
	for i in 2 ..< 8 {testing.expect_value(t, out[i], f64(1000 + i))}
	testing.expect_value(t, out[8], -1)
}
