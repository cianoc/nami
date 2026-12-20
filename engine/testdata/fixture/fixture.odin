// Test synthdefs. Contextless: no allocation, no printing, nothing touching `context`.
package fixture

import "engine:abi"

Level_State :: struct #align(64) {
	level: f64,
}

LEVEL_DEFAULT :: 0.5

@(rodata)
level_params := [1]abi.Param_Desc{{name = "level", default_value = LEVEL_DEFAULT, min = 0, max = 1}}

@(rodata)
out_ports := [1]abi.Port_Desc{{channels = 1, bus_param = -1, bus = 0, mode = abi.PORT_SUM}}

level_desc := abi.Synth_Desc {
	struct_size   = size_of(abi.Synth_Desc),
	abi_version   = abi.SYNTH_ABI_VERSION,
	name          = "fixture_level",
	state_size    = state_size,
	state_align   = 64,
	num_params    = 1,
	params        = raw_data(level_params[:]),
	num_out       = 1,
	num_out_ports = 1,
	out_ports     = raw_data(out_ports[:]),
	shared_size   = shared_size,
	load          = load,
	prepare       = level_prepare,
	start         = level_start,
	process       = level_process,
	reset         = level_reset,
}

ramp_desc := abi.Synth_Desc {
	struct_size   = size_of(abi.Synth_Desc),
	abi_version   = abi.SYNTH_ABI_VERSION,
	name          = "fixture_ramp",
	state_size    = state_size,
	state_align   = 64,
	num_out       = 1,
	num_out_ports = 1,
	out_ports     = raw_data(out_ports[:]),
	shared_size   = shared_size,
	load          = load,
	prepare       = noop_prepare,
	start         = noop_start,
	process       = ramp_process,
	reset         = noop_reset,
}

descs := [2]^abi.Synth_Desc{&level_desc, &ramp_desc}

@(export)
synth_descriptors :: proc "c" (count: ^int) -> [^]^abi.Synth_Desc {
	count^ = len(descs)
	return raw_data(descs[:])
}

state_size :: proc "c" (sample_rate: f64) -> int {return size_of(Level_State)}
shared_size :: proc "c" (sample_rate: f64) -> int {return 0}
load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}

level_prepare :: proc "c" (state: rawptr, shared: rawptr) {
	(^Level_State)(state).level = LEVEL_DEFAULT
}

level_start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {
	s := (^Level_State)(state)
	s.level = LEVEL_DEFAULT
	if args == nil {return}
	for i in 0 ..< args.count {
		if args.indices[i] == 0 {s.level = args.values[i]}
	}
}

level_reset :: proc "c" (state: rawptr, shared: rawptr) {
	(^Level_State)(state).level = LEVEL_DEFAULT
}

level_process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {
	s := (^Level_State)(state)
	out := ctx.outputs[0]
	end := ctx.start + ctx.frames
	pos := ctx.start
	ev := ctx.events
	for _ in 0 ..< ctx.num_events {
		h := (^abi.Event_Header)(ev)
		if h.type == abi.EVENT_PARAM && h.port == 0 {
			off := clamp(int(h.offset), pos, end)
			for i in pos ..< off {out[i] = s.level}
			pos = off
			s.level = abi.param_event_values((^abi.Param_Event)(ev))[0] // a scalar: count 1
		}
		ev = ev[h.size:]
	}
	for i in pos ..< end {out[i] = s.level}
}

noop_prepare :: proc "c" (state: rawptr, shared: rawptr) {}
noop_start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {}
noop_reset :: proc "c" (state: rawptr, shared: rawptr) {}

ramp_process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {
	out := ctx.outputs[0]
	for i in ctx.start ..< ctx.start + ctx.frames {
		out[i] = f64(ctx.sample_time + i64(i))
	}
}
