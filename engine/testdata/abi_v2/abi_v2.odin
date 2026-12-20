// Test synthdef claiming synth ABI v2, the version before Param_Desc gained
// kind and max_length; the loader must refuse it (it would read v2's 32-byte
// Param_Desc entries with the 48-byte stride of v3 and later). Otherwise valid.
package abi_v2

import "engine:abi"

state_size :: proc "c" (sample_rate: f64) -> int {return 0}
shared_size :: proc "c" (sample_rate: f64) -> int {return 0}
load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}
prepare :: proc "c" (state: rawptr, shared: rawptr) {}
start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {}
process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {}
reset :: proc "c" (state: rawptr, shared: rawptr) {}

desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = 2,
	name        = "abi_v2",
	state_size  = state_size,
	state_align = 64,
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
