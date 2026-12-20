// Test synthdef that is valid except for an array parameter whose max_length
// is above abi.MAX_ARRAY_LENGTH; the loader must refuse it (the engine sizes
// event buffers from max_length).
package bad_param

import "engine:abi"

state_size :: proc "c" (sample_rate: f64) -> int {return 0}
shared_size :: proc "c" (sample_rate: f64) -> int {return 0}
load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}
prepare :: proc "c" (state: rawptr, shared: rawptr) {}
start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {}
process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {}
reset :: proc "c" (state: rawptr, shared: rawptr) {}

params := [2]abi.Param_Desc {
	{name = "freq", default_value = 440, min = 20, max = 20000},
	{name = "huge", kind = abi.PARAM_ARRAY, max_length = abi.MAX_ARRAY_LENGTH + 1},
}

desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = abi.SYNTH_ABI_VERSION,
	name        = "bad_param",
	state_size  = state_size,
	state_align = 64,
	num_params  = len(params),
	params      = raw_data(params[:]),
	shared_size = shared_size,
	load        = load,
	prepare     = prepare,
	start       = start,
	process     = process,
	reset       = reset,
}

descs := [1]^abi.Synth_Desc{&desc}

@(export)
synth_descriptors :: proc "c" (count: ^int) -> [^]^abi.Synth_Desc {
	count^ = len(descs)
	return raw_data(descs[:])
}
