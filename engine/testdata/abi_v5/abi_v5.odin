// Test synthdef claiming synth ABI v5, the version before Synth_Desc gained
// image_size and Load_Env the failed stability check; the loader must refuse
// it. Its struct_size is a v5 library's: it ends before image_size. Otherwise
// valid.
package abi_v5

import "engine:abi"

state_size :: proc "c" (sample_rate: f64) -> int {return 0}
shared_size :: proc "c" (sample_rate: f64) -> int {return 0}
load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}
prepare :: proc "c" (state: rawptr, shared: rawptr) {}
start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {}
process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {}
reset :: proc "c" (state: rawptr, shared: rawptr) {}

desc := abi.Synth_Desc {
	struct_size = u32(offset_of(abi.Synth_Desc, image_size)),
	abi_version = 5,
	name        = "abi_v5",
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
