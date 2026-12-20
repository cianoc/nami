// Test synthdef with one parameter of each kind (synth ABI v3); the engine
// tests read its Param_Desc entries back. It computes nothing.
package typed_params

import "engine:abi"

@(rodata)
params := [5]abi.Param_Desc {
	{name = "freq", default_value = 440, min = 20, max = 20000},
	{name = "note", default_value = 60, min = 0, max = 127, kind = abi.PARAM_INT},
	{name = "gate", default_value = 0, min = 0, max = 1, kind = abi.PARAM_BOOL},
	{name = "wave", default_value = 1, min = 0, max = 2, kind = abi.PARAM_ENUM},
	{name = "freqs", default_value = 0, min = 0hFFF0000000000000, max = 0h7FF0000000000000, kind = abi.PARAM_ARRAY, max_length = 16},
}

state_size :: proc "c" (sample_rate: f64) -> int {return 0}
shared_size :: proc "c" (sample_rate: f64) -> int {return 0}
load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}
prepare :: proc "c" (state: rawptr, shared: rawptr) {}
start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {}
process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {}
reset :: proc "c" (state: rawptr, shared: rawptr) {}

desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = abi.SYNTH_ABI_VERSION,
	name        = "typed_params",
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
