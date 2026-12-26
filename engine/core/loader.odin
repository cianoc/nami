package core

import "core:fmt"
import "core:math"
import "core:mem"
import "core:strings"
import "core:sys/info"
import "core:sys/posix"
import "engine:abi"

_ :: info // used only on amd64 (host_cpu_features)

// Control-thread only. Opens synthdef libraries, validates every descriptor and
// instantiates each synthdef's shared data. Never touches the audio thread.

Load_Error :: enum {
	None,
	Open_Failed,
	No_Descriptors,
	Abi_Mismatch,
	Struct_Too_Small,
	Cpu_Features_Missing,
	Missing_Proc,
	Duplicate_Name,
	Bad_Param,
}

// One per opened library. Every Loaded_Def of that library holds a reference;
// unload_def closes the library when the last one goes.
Loaded_Lib :: struct {
	handle:   posix.Symbol_Table,
	refcount: int,
}

// One per synthdef in a library. Allocated with context.allocator, owned by the caller.
// A synthdef is identified by its descriptor name, which for libraries the Lisp
// compiler builds is its content hash in lowercase hex (def_hash).
Loaded_Def :: struct {
	desc:     ^abi.Synth_Desc,
	lib:      rawptr, // ^Loaded_Lib
	shared:   rawptr, // desc.shared_size(sample_rate) bytes, 64-aligned, zeroed; nil when the size is 0
	refcount: int, // kept by the owner (Control: one per display name bound to it, one per node); 0 after loading
}

// A synthdef refused because its stability check failed when it was loaded.
// Both strings are owned by whoever owns the list (delete_failed_checks).
Failed_Check :: struct {
	name:    string, // the descriptor's name
	message: string,
}

delete_failed_checks :: proc(failed: ^[dynamic]Failed_Check) {
	for f in failed {
		delete(f.name)
		delete(f.message)
	}
	delete(failed^)
}

// A stability check's message: in `control`, ~A becomes the next of `args` and
// ~~ a tilde. Anything else is copied, a ~A without an argument included (the
// compiler emits neither). A whole number below 1e15 prints as an integer, any
// other as %.6g, and NaN and infinity as NaN, +Inf and -Inf.
format_check_message :: proc(control: cstring, args: []f64, allocator := context.allocator) -> string {
	text := string(control)
	b := strings.builder_make(allocator)
	next := 0
	for i := 0; i < len(text); i += 1 {
		directive := text[i + 1] if text[i] == '~' && i + 1 < len(text) else 0
		switch {
		case directive == '~':
			strings.write_byte(&b, '~')
			i += 1
		case directive == 'A' && next < len(args):
			x := args[next]
			next += 1
			i += 1
			if abs(x) < 1e15 && x == math.trunc(x) {
				fmt.sbprintf(&b, "%d", i64(x))
			} else {
				fmt.sbprintf(&b, "%.6g", x)
			}
		case:
			strings.write_byte(&b, text[i])
		}
	}
	return strings.to_string(b)
}

// The key a def is registered under: its descriptor name (the hex content hash).
// Points into the library, so it is valid while the def is loaded.
def_hash :: proc(d: ^Loaded_Def) -> string {
	return string(d.desc.name)
}

// How errors name a node or a synthdef: display name plus the first 6 characters
// of the hash, e.g. "test-tone@0b41c2". Allocated with `allocator`.
def_label :: proc(display_name: string, hash: string, allocator := context.allocator) -> string {
	return fmt.aprintf("%s@%s", display_name, hash[:min(6, len(hash))], allocator = allocator)
}

SHARED_ALIGN :: 64

// CPU feature bits (abi.CPU_*) this host can run.
host_cpu_features :: proc() -> (features: u64) {
	when ODIN_ARCH == .arm64 {
		return abi.CPU_NEON
	} else when ODIN_ARCH == .amd64 {
		f := info.cpu_features()
		if .sse42 in f {features |= abi.CPU_SSE42}
		if .avx2 in f {features |= abi.CPU_AVX2}
		if .fma in f {features |= abi.CPU_FMA}
		return
	} else {
		return 0
	}
}

// Shared-library extension for this OS, without the dot.
dylib_ext :: proc() -> string {
	when ODIN_OS == .Darwin {
		return "dylib"
	} else {
		return "so"
	}
}

// Describes descriptor `i` for messages. Reads `name` only if the declared struct covers it.
@(private = "file")
desc_label :: proc(d: ^abi.Synth_Desc, i: int) -> string {
	if uintptr(d.struct_size) >= offset_of(abi.Synth_Desc, name) + size_of(cstring) && d.name != nil {
		return fmt.tprintf("'%s'", d.name)
	}
	return fmt.tprintf("<unnamed #%d>", i)
}

// Checks one descriptor, reading only fields its declared struct_size covers.
// Order: abi_version, struct_size, cpu_features, procs. The message is allocated with context.allocator.
@(private = "file")
validate_desc :: proc(path: string, d: ^abi.Synth_Desc, i: int, host: u64) -> (Load_Error, string) {
	if d == nil {
		return .No_Descriptors, fmt.aprintf("%s: descriptor %d is null", path, i)
	}
	size := uintptr(d.struct_size) // offset 0: always readable
	if size < offset_of(abi.Synth_Desc, abi_version) + size_of(u32) {
		return .Struct_Too_Small, fmt.aprintf(
			"%s: synthdef %s: struct_size %d cannot even hold abi_version",
			path, desc_label(d, i), size,
		)
	}
	if d.abi_version != abi.SYNTH_ABI_VERSION {
		return .Abi_Mismatch, fmt.aprintf(
			"%s: synthdef %s: abi_version %d, engine supports %d",
			path, desc_label(d, i), d.abi_version, abi.SYNTH_ABI_VERSION,
		)
	}
	if size < size_of(abi.Synth_Desc) {
		return .Struct_Too_Small, fmt.aprintf(
			"%s: synthdef %s: struct_size %d, need at least %d",
			path, desc_label(d, i), size, size_of(abi.Synth_Desc),
		)
	}
	if missing := d.cpu_features & ~host; missing != 0 {
		return .Cpu_Features_Missing, fmt.aprintf(
			"%s: synthdef %s: needs CPU features 0x%x, host has 0x%x (missing 0x%x)",
			path, desc_label(d, i), d.cpu_features, host, missing,
		)
	}
	missing_proc := ""
	switch {
	case d.state_size == nil:  missing_proc = "state_size"
	case d.shared_size == nil: missing_proc = "shared_size"
	case d.load == nil:        missing_proc = "load"
	case d.prepare == nil:     missing_proc = "prepare"
	case d.start == nil:       missing_proc = "start"
	case d.process == nil:     missing_proc = "process"
	case d.reset == nil:       missing_proc = "reset"
	}
	if missing_proc != "" {
		return .Missing_Proc, fmt.aprintf("%s: synthdef %s: required proc '%s' is nil", path, desc_label(d, i), missing_proc)
	}
	if problem := param_desc_problem(d); problem != "" {
		defer delete(problem)
		return .Bad_Param, fmt.aprintf("%s: synthdef %s: %s", path, desc_label(d, i), problem)
	}
	return .None, ""
}

// "" when every Param_Desc of `d` has a known kind and a max_length that
// suits it (1 to abi.MAX_ARRAY_LENGTH for an array, 0 otherwise); else what
// is wrong with the first bad one, allocated. The engine sizes each node's
// event buffer from max_length (max_event_size), so it must be in range.
param_desc_problem :: proc(d: ^abi.Synth_Desc) -> string {
	if d.num_params < 0 || (d.num_params > 0 && d.params == nil) {
		return fmt.aprintf("num_params %d with params %p", d.num_params, d.params)
	}
	for k in 0 ..< d.num_params {
		p := d.params[k]
		switch {
		case p.kind > abi.PARAM_ARRAY:
			return fmt.aprintf("parameter %s (index %d) has unknown kind %d", p.name, k, p.kind)
		case p.kind == abi.PARAM_ARRAY && (p.max_length < 1 || p.max_length > abi.MAX_ARRAY_LENGTH):
			return fmt.aprintf(
				"array parameter %s (index %d) has max_length %d, outside 1 to %d",
				p.name, k, p.max_length, abi.MAX_ARRAY_LENGTH,
			)
		case p.kind != abi.PARAM_ARRAY && p.max_length != 0:
			return fmt.aprintf("parameter %s (index %d) is not an array but has max_length %d", p.name, k, p.max_length)
		}
	}
	return ""
}

// Open `path`, validate every descriptor, then append one def per descriptor to `out`,
// in order. A descriptor whose name is already a key of `known` is not loaded again:
// the def from `known` is appended. The others are loaded (shared data allocated,
// `load` called) into one new Loaded_Lib, with refcount 0. When every descriptor
// is known the library is closed again and nothing new is created.
// A def whose stability check fails (its `load` sets Load_Env.failed) is freed and
// appended to `failed` instead of `out`, which is no error: the library's other defs
// load as usual, and a library with no def left is closed. Each `load` is given its
// own copy of `env`, which is not written.
// All-or-nothing on an error: nothing is appended, no `load` has been called, and the
// library is closed. The returned message names the file (and the synthdef for descriptor
// errors) and is allocated with context.allocator; the caller owns it. On success it is "".
load_library :: proc(
	path: string,
	env: ^abi.Load_Env,
	out: ^[dynamic]^Loaded_Def,
	failed: ^[dynamic]Failed_Check,
	known: map[string]^Loaded_Def = nil,
) -> (Load_Error, string) {
	// Darwin defaults to RTLD_GLOBAL; keep each synthdef library's symbols private.
	handle := posix.dlopen(fmt.ctprintf("%s", path), posix.RTLD_LOCAL + {.NOW})
	if handle == nil {
		return .Open_Failed, fmt.aprintf("%s: cannot open library: %s", path, posix.dlerror())
	}

	sym := posix.dlsym(handle, "synth_descriptors")
	if sym == nil {
		posix.dlclose(handle)
		return .No_Descriptors, fmt.aprintf("%s: no synth_descriptors symbol", path)
	}
	describe := cast(proc "c" (count: ^int) -> [^]^abi.Synth_Desc)sym
	count: int
	descs := describe(&count)
	if descs == nil || count <= 0 {
		posix.dlclose(handle)
		return .No_Descriptors, fmt.aprintf("%s: library exports no synthdefs", path)
	}

	// Validate everything before loading anything.
	host := host_cpu_features()
	for i in 0 ..< count {
		if err, msg := validate_desc(path, descs[i], i, host); err != .None {
			posix.dlclose(handle) // after formatting: names in msg were copied, descriptors live in the library
			return err, msg
		}
		for j in 0 ..< i {
			if string(descs[j].name) == string(descs[i].name) {
				msg := fmt.aprintf("%s: synthdefs %d and %d are both named %s", path, j, i, desc_label(descs[i], i))
				posix.dlclose(handle)
				return .Duplicate_Name, msg
			}
		}
	}

	lib: ^Loaded_Lib // its refcount: the defs of this library in out
	for i in 0 ..< count {
		d := descs[i]
		if old, found := known[string(d.name)]; found {
			append(out, old)
			continue
		}
		if lib == nil {
			lib = new(Loaded_Lib)
			lib.handle = handle
		}
		def := new(Loaded_Def)
		def.desc = d
		def.lib = lib
		if size := d.shared_size(env.sample_rate); size > 0 {
			def.shared, _ = mem.alloc(size, SHARED_ALIGN) // zeroed
		}
		def_env := env^ // a copy each, so one def's failure is not found in the next's
		d.load(def.shared, &def_env)
		if def_env.failed {
			// Copied while the library, which holds both texts, is open.
			num_args := clamp(def_env.num_check_args, 0, len(def_env.check_args))
			append(failed, Failed_Check{
				name    = strings.clone(string(d.name)),
				message = format_check_message(def_env.check_control, def_env.check_args[:num_args]),
			})
			free(def.shared)
			free(def)
			continue
		}
		lib.refcount += 1
		append(out, def)
	}
	if lib == nil || lib.refcount == 0 {
		// Every synthdef was loaded already, or failed its check: nothing uses this open.
		free(lib)
		posix.dlclose(handle)
	}
	return .None, ""
}

// Frees a def nothing refers to any more (the caller has checked its refcount
// and dropped it from any registry): its shared data and the def itself, and its
// library once the library's last def is gone (closed_lib: it was closed and
// freed). Control side, never while the RT side may still run one of the def's nodes.
unload_def :: proc(d: ^Loaded_Def) -> (closed_lib: bool) {
	lib := (^Loaded_Lib)(d.lib)
	free(d.shared)
	free(d)
	if lib == nil {return false}
	lib.refcount -= 1
	if lib.refcount > 0 {return false}
	posix.dlclose(lib.handle)
	free(lib)
	return true
}
