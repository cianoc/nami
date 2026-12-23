// Test synthdef that keeps the node seed its start receives (Start_Args.seed,
// synth ABI v5) in its state, for tests to read: the state is one u64. A
// Start_Args too short to hold a seed (struct_size) leaves SEED_ABSENT.
// No parameters and no outputs.
package seed_probe

import "engine:abi"

SEED_ABSENT :: u64(0xDEAD)

State :: struct #align(64) {
	seed: u64,
}

state_size :: proc "c" (sample_rate: f64) -> int {return size_of(State)}
shared_size :: proc "c" (sample_rate: f64) -> int {return 0}
load :: proc "c" (shared: rawptr, env: ^abi.Load_Env) {}
prepare :: proc "c" (state: rawptr, shared: rawptr) {(^State)(state).seed = SEED_ABSENT}
reset :: proc "c" (state: rawptr, shared: rawptr) {(^State)(state).seed = SEED_ABSENT}
process :: proc "c" (state: rawptr, shared: rawptr, ctx: ^abi.Process_Ctx) {}

start :: proc "c" (state: rawptr, shared: rawptr, args: ^abi.Start_Args) {
	if args != nil && int(args.struct_size) >= int(offset_of(abi.Start_Args, seed)) + size_of(u64) {
		(^State)(state).seed = args.seed
	}
}

desc := abi.Synth_Desc {
	struct_size = size_of(abi.Synth_Desc),
	abi_version = abi.SYNTH_ABI_VERSION,
	name        = "seed_probe",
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
