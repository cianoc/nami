package core

import "core:encoding/endian"

// Wire protocol v8 (client <-> engine), carried over the SPSC byte rings.
//
// Everything is little-endian. A message is a packed byte stream, not a
// struct image: fields are NOT aligned (after a string the next i64 sits at
// an odd offset), so every field is read and written with unaligned-safe
// accessors and nothing is ever cast to a struct pointer.
//
// Header (16 bytes): size u32 (whole message, header included), type u16,
// flags u16 (written as 0, ignored on read), request_id u64.
//
// Strings are u16 length + UTF-8 bytes. Decoding never allocates: strings
// are slices into the message bytes, and parameter entries stay as raw byte
// slices read through next_param_entry and param_entry_value.
//
// A parameter entry (NEW_NODE, SET_PARAM) is index u16, count u16, then
// count f64 values: count is 1 for a scalar parameter, and 0 to max_length
// for an array parameter, whose elements are set all at once. Decoded values therefore
// borrow the input buffer and are valid only while it is.
//
// Decoding is strict: size must equal len(bytes) exactly, every field must
// fit, and the payload must be consumed exactly. Encoders return 0 when the
// buffer is too small and never write past it.

// v3: LOAD_SYNTHDEF carries a list of entries {path, descriptor, display_name}.
// v4: HELLO_OK adds device_latency and callback_period; STATUS / STATUS_OK.
// v5: the rename to Nami (shared-memory prefix /nmi-, magic NMI1); the wire
// layout is unchanged from v4.
// v6: array parameters. Every NEW_NODE and SET_PARAM parameter entry is
// index u16, count u16, values f64 * count.
// v7: random seeds. SET_SEED (seed u64) sets the global seed; NEW_NODE gains
// has_seed u8 (0 or 1) and seed u64 after frac: with has_seed 1 the node's
// seed is that seed, else the engine derives it from the global seed and the
// node ID. The seed is sent (0) even without has_seed.
// v8: the error kind load_check_failed; the wire layout is unchanged from v7.
PROTOCOL_VERSION :: 8
HEADER_SIZE :: 16
PARAM_ENTRY_HEADER :: 4 // index u16 + count u16; count f64 values follow

Msg_Header :: struct {
	size:       u32,
	type:       u16,
	flags:      u16,
	request_id: u64,
}
#assert(size_of(Msg_Header) == HEADER_SIZE)

// Commands (client -> engine).
MSG_HELLO :: 1
MSG_LOAD_SYNTHDEF :: 2
MSG_NEW_NODE :: 3
MSG_SET_PARAM :: 4
MSG_FREE_NODE :: 5
MSG_RENDER :: 6
MSG_QUIT :: 7
MSG_STATUS :: 8
MSG_SET_SEED :: 9

// Replies (engine -> client).
MSG_OK :: 100
MSG_HELLO_OK :: 101
MSG_ERROR :: 102
MSG_LATE :: 103
MSG_STATUS_OK :: 104

Error_Kind :: enum u16 {
	bad_message       = 1,
	protocol_version  = 2,
	load_failed       = 3,
	unknown_synthdef  = 4,
	unknown_node      = 5,
	bad_param         = 6,
	not_offline       = 7,
	io_error          = 8,
	invalid_argument  = 9,
	array_pool_full   = 10, // a SET_PARAM's values do not fit in the free array chunks
	load_check_failed = 11, // a synthdef's stability check failed; node_id is the index of the failing LOAD entry
}

// `time` is speaker time in samples; -1 means "as soon as possible".
Cmd_Hello :: struct {
	protocol_version: u32,
}
// Loads the libraries the entries name (each path once, unless its hashes are
// loaded already) and binds every entry's display name to the descriptor of
// that name in its library (the latest bind wins). All entries are validated
// first; if any fails nothing is bound. The entries stay in their wire form
// (count entries in entries_raw, each three strings: path, descriptor,
// display_name), so decoding never allocates; read them with next_load_entry,
// build them with make_load_cmd.
Load_Entry :: struct {
	path:         string,
	descriptor:   string, // the descriptor's name in its library (the hash, for compiled synthdefs)
	display_name: string,
}
Cmd_Load_Synthdef :: struct {
	count:       u16, // at least 1
	entries_raw: []u8,
}
Cmd_New_Node :: struct {
	node_id:    u64,
	def_name:   string, // a display name, resolved to the hash currently bound to it
	time:       i64,
	frac:       f64,
	has_seed:   bool, // u8 on the wire, 0 or 1: the node's seed is `seed`, not derived
	seed:       u64,
	count:      u16, // parameter entries
	params_raw: []u8, // count entries back to back; read with next_param_entry
}
// One parameter entry: index, count, then the values (count * 8 bytes).
Cmd_Set_Param :: struct {
	node_id:    u64,
	time:       i64,
	frac:       f64,
	index:      u16,
	count:      u16, // values: 1 for a scalar parameter, 0 to max_length for an array
	values_raw: []u8, // count * 8 bytes; read with param_entry_value
}
Cmd_Free_Node :: struct {
	node_id: u64,
	time:    i64,
	frac:    f64,
}
Cmd_Render :: struct {
	until:  i64,
	path:   string,
	format: u8, // 0 = f32, 1 = f64
}
Cmd_Quit :: struct {}
// No payload; replied to with STATUS_OK.
Cmd_Status :: struct {}
// Sets the global seed, from which the seeds of nodes whose NEW_NODE is
// received after it derive (docs/spec.md, "Random numbers"); replied to with OK.
Cmd_Set_Seed :: struct {
	seed: u64,
}

Command :: union {
	Cmd_Hello,
	Cmd_Load_Synthdef,
	Cmd_New_Node,
	Cmd_Set_Param,
	Cmd_Free_Node,
	Cmd_Render,
	Cmd_Quit,
	Cmd_Status,
	Cmd_Set_Seed,
}

Reply_Ok :: struct {}
Reply_Hello_Ok :: struct {
	client_id:        u16,
	protocol_version: u32,
	sample_rate:      f64,
	block_size:       u32,
	num_outputs:      u32,
	output_latency:   i64,
	device_latency:   u32, // D, frames (0 without a device)
	callback_period:  u32, // the device's callback period, frames (0 without a device)
}
Reply_Error :: struct {
	kind:    Error_Kind,
	node_id: u64,
	message: string,
}
Reply_Late :: struct { // request_id is always 0
	node_id: u64,
	late_by: i64,
}
// Device health estimates (Device_Counters; 0 without a device) and the
// late-event counts. late_events counts every late event the RT side
// detected, including those whose report was dropped;
// late_notifications_dropped = Engine.late_dropped (late_out full) +
// Control_Rt.late_reports_dropped (RT -> control ring full).
Reply_Status_Ok :: struct {
	callbacks:                  u64,
	late_callbacks:             u64,
	likely_underruns:           u64,
	worst_gap_ns:               u64,
	oversized_callbacks:        u64,
	late_events:                u64,
	late_notifications_dropped: u64,
}

Reply :: union {
	Reply_Ok,
	Reply_Hello_Ok,
	Reply_Error,
	Reply_Late,
	Reply_Status_Ok,
}

// ---------------------------------------------------------------- readers

@(private = "file")
Reader :: struct {
	b:   []u8,
	pos: int,
	ok:  bool,
}

@(private = "file")
rd_take :: proc "contextless" (r: ^Reader, n: int) -> []u8 {
	if !r.ok || n < 0 || n > len(r.b) - r.pos {
		r.ok = false
		return nil
	}
	s := r.b[r.pos:r.pos + n]
	r.pos += n
	return s
}

@(private = "file")
rd_u8 :: proc "contextless" (r: ^Reader) -> u8 {
	s := rd_take(r, 1)
	return s[0] if r.ok else 0
}

@(private = "file")
rd_u16 :: proc "contextless" (r: ^Reader) -> u16 {
	s := rd_take(r, 2)
	if !r.ok {return 0}
	v, _ := endian.get_u16(s, .Little)
	return v
}

@(private = "file")
rd_u32 :: proc "contextless" (r: ^Reader) -> u32 {
	s := rd_take(r, 4)
	if !r.ok {return 0}
	v, _ := endian.get_u32(s, .Little)
	return v
}

@(private = "file")
rd_u64 :: proc "contextless" (r: ^Reader) -> u64 {
	s := rd_take(r, 8)
	if !r.ok {return 0}
	v, _ := endian.get_u64(s, .Little)
	return v
}

@(private = "file")
rd_i64 :: proc "contextless" (r: ^Reader) -> i64 {
	return i64(rd_u64(r))
}

@(private = "file")
rd_f64 :: proc "contextless" (r: ^Reader) -> f64 {
	return transmute(f64)rd_u64(r)
}

@(private = "file")
rd_str :: proc "contextless" (r: ^Reader) -> string {
	n := int(rd_u16(r))
	s := rd_take(r, n)
	if !r.ok || n == 0 {return ""}
	return string(s)
}

// Parses and validates the header. On success `body` is the payload.
@(private = "file")
parse_header :: proc "contextless" (bytes: []u8) -> (type: u16, request_id: u64, body: []u8, ok: bool) {
	if len(bytes) < HEADER_SIZE {return}
	r := Reader{b = bytes, ok = true}
	size := rd_u32(&r)
	type = rd_u16(&r)
	_ = rd_u16(&r) // flags
	request_id = rd_u64(&r)
	if int(size) != len(bytes) {return}
	return type, request_id, bytes[HEADER_SIZE:], true
}

// ---------------------------------------------------------------- writers

@(private = "file")
Writer :: struct {
	b:   []u8,
	pos: int,
	ok:  bool,
}

@(private = "file")
wr_take :: proc "contextless" (w: ^Writer, n: int) -> []u8 {
	if !w.ok || n < 0 || n > len(w.b) - w.pos {
		w.ok = false
		return nil
	}
	s := w.b[w.pos:w.pos + n]
	w.pos += n
	return s
}

@(private = "file")
wr_u8 :: proc "contextless" (w: ^Writer, v: u8) {
	s := wr_take(w, 1)
	if w.ok {s[0] = v}
}

@(private = "file")
wr_u16 :: proc "contextless" (w: ^Writer, v: u16) {
	s := wr_take(w, 2)
	if w.ok {endian.put_u16(s, .Little, v)}
}

@(private = "file")
wr_u32 :: proc "contextless" (w: ^Writer, v: u32) {
	s := wr_take(w, 4)
	if w.ok {endian.put_u32(s, .Little, v)}
}

@(private = "file")
wr_u64 :: proc "contextless" (w: ^Writer, v: u64) {
	s := wr_take(w, 8)
	if w.ok {endian.put_u64(s, .Little, v)}
}

@(private = "file")
wr_i64 :: proc "contextless" (w: ^Writer, v: i64) {
	wr_u64(w, u64(v))
}

@(private = "file")
wr_f64 :: proc "contextless" (w: ^Writer, v: f64) {
	wr_u64(w, transmute(u64)v)
}

@(private = "file")
wr_str :: proc "contextless" (w: ^Writer, s: string) {
	if len(s) > 0xFFFF {
		w.ok = false
		return
	}
	wr_u16(w, u16(len(s)))
	d := wr_take(w, len(s))
	if w.ok {copy(d, transmute([]u8)s)}
}

@(private = "file")
wr_header :: proc "contextless" (w: ^Writer, type: u16, request_id: u64) {
	wr_u32(w, 0) // size, patched by wr_finish
	wr_u16(w, type)
	wr_u16(w, 0) // flags
	wr_u64(w, request_id)
}

// Patches the size field. Returns bytes written, or 0 if anything didn't fit.
@(private = "file")
wr_finish :: proc "contextless" (w: ^Writer) -> int {
	if !w.ok || w.pos > int(max(u32)) {return 0}
	endian.put_u32(w.b[0:4], .Little, u32(w.pos))
	return w.pos
}

// ---------------------------------------------------------------- params

// A parameter entry read from a message: `count` values in values_raw.
Param_Entry :: struct {
	index:      u16,
	count:      u16,
	values_raw: []u8, // count * 8 bytes, little-endian f64s
}

// The bytes of a parameter entry of `count` values.
param_entry_size :: #force_inline proc "contextless" (count: int) -> int {
	return PARAM_ENTRY_HEADER + 8 * count
}

// Value k (0 <= k < count) of an entry's values_raw.
param_entry_value :: #force_inline proc "contextless" (values_raw: []u8, k: int) -> f64 {
	v, _ := endian.get_f64(values_raw[k * 8:k * 8 + 8], .Little)
	return v
}

// Reads the parameter entry at byte offset `pos` of `raw` (a NEW_NODE's
// params_raw) and advances `pos`. ok is false at the end or on a truncated entry.
next_param_entry :: proc "contextless" (raw: []u8, pos: ^int) -> (e: Param_Entry, ok: bool) {
	r := Reader{b = raw, pos = pos^, ok = true}
	e.index = rd_u16(&r)
	e.count = rd_u16(&r)
	e.values_raw = rd_take(&r, 8 * int(e.count))
	if !r.ok {return {}, false}
	pos^ = r.pos
	return e, true
}

// Writes a parameter entry (index, len(values), values) at byte offset `pos`
// of `raw`, for building Cmd_New_Node.params_raw; returns the offset after
// it, or -1 if it does not fit (or has more than 65535 values).
put_param_entry :: proc "contextless" (raw: []u8, pos: int, index: u16, values: []f64) -> int {
	if len(values) > int(max(u16)) {return -1}
	w := Writer{b = raw, pos = pos, ok = true}
	wr_u16(&w, index)
	wr_u16(&w, u16(len(values)))
	for v in values {wr_f64(&w, v)}
	return w.pos if w.ok else -1
}

// Writes `values` as an entry's values_raw (8 bytes each) into `raw`, for
// building Cmd_Set_Param; returns the bytes written, or -1 if they do not fit.
put_param_values :: proc "contextless" (raw: []u8, values: []f64) -> int {
	w := Writer{b = raw, ok = true}
	for v in values {wr_f64(&w, v)}
	return w.pos if w.ok else -1
}

// Reads the entry at byte offset `pos` of a decoded LOAD_SYNTHDEF's entries_raw
// and advances `pos`. ok is false at the end or on a malformed entry.
next_load_entry :: proc "contextless" (c: Cmd_Load_Synthdef, pos: ^int) -> (e: Load_Entry, ok: bool) {
	r := Reader{b = c.entries_raw, pos = pos^, ok = true}
	e.path = rd_str(&r)
	e.descriptor = rd_str(&r)
	e.display_name = rd_str(&r)
	if !r.ok {return {}, false}
	pos^ = r.pos
	return e, true
}

// Builds a Cmd_Load_Synthdef from `entries` (at least 1, each string at most
// 65535 bytes); ok is false otherwise. Free with delete_load_cmd.
make_load_cmd :: proc(entries: []Load_Entry, allocator := context.allocator) -> (c: Cmd_Load_Synthdef, ok: bool) {
	if len(entries) == 0 || len(entries) > int(max(u16)) {return}
	size := 0
	for e in entries {
		for s in ([3]string{e.path, e.descriptor, e.display_name}) {
			if len(s) > int(max(u16)) {return}
			size += 2 + len(s)
		}
	}
	raw := make([]u8, size, allocator)
	w := Writer{b = raw, ok = true}
	for e in entries {
		wr_str(&w, e.path)
		wr_str(&w, e.descriptor)
		wr_str(&w, e.display_name)
	}
	return Cmd_Load_Synthdef{count = u16(len(entries)), entries_raw = raw}, true
}

delete_load_cmd :: proc(c: Cmd_Load_Synthdef, allocator := context.allocator) {
	delete(c.entries_raw, allocator)
}

// ---------------------------------------------------------------- commands

// Returns (request_id, command, ok). ok is false for any malformed message.
decode_command :: proc "contextless" (bytes: []u8) -> (request_id: u64, c: Command, ok: bool) {
	type, rid, body, hok := parse_header(bytes)
	if !hok {return}
	r := Reader{b = body, ok = true}
	switch type {
	case MSG_HELLO:
		c = Cmd_Hello{protocol_version = rd_u32(&r)}
	case MSG_LOAD_SYNTHDEF:
		l: Cmd_Load_Synthdef
		l.count = rd_u16(&r)
		if !r.ok || l.count == 0 {return}
		l.entries_raw = rd_take(&r, len(body) - r.pos)
		// The entries must exactly fill the remainder.
		pos := 0
		for _ in 0 ..< l.count {
			_, eok := next_load_entry(l, &pos)
			if !eok {return}
		}
		if pos != len(l.entries_raw) {return}
		c = l
	case MSG_NEW_NODE:
		n: Cmd_New_Node
		n.node_id = rd_u64(&r)
		n.def_name = rd_str(&r)
		n.time = rd_i64(&r)
		n.frac = rd_f64(&r)
		has_seed := rd_u8(&r)
		if has_seed > 1 {return}
		n.has_seed = has_seed == 1
		n.seed = rd_u64(&r)
		n.count = rd_u16(&r)
		if !r.ok {return}
		// The entries must exactly fill the remainder.
		n.params_raw = rd_take(&r, len(body) - r.pos)
		pos := 0
		for _ in 0 ..< n.count {
			_, eok := next_param_entry(n.params_raw, &pos)
			if !eok {return}
		}
		if pos != len(n.params_raw) {return}
		c = n
	case MSG_SET_PARAM:
		s: Cmd_Set_Param
		s.node_id = rd_u64(&r)
		s.time = rd_i64(&r)
		s.frac = rd_f64(&r)
		s.index = rd_u16(&r)
		s.count = rd_u16(&r)
		s.values_raw = rd_take(&r, 8 * int(s.count))
		c = s
	case MSG_FREE_NODE:
		f: Cmd_Free_Node
		f.node_id = rd_u64(&r)
		f.time = rd_i64(&r)
		f.frac = rd_f64(&r)
		c = f
	case MSG_RENDER:
		rn: Cmd_Render
		rn.until = rd_i64(&r)
		rn.path = rd_str(&r)
		rn.format = rd_u8(&r)
		if rn.format > 1 {return}
		c = rn
	case MSG_QUIT:
		c = Cmd_Quit{}
	case MSG_STATUS:
		c = Cmd_Status{}
	case MSG_SET_SEED:
		c = Cmd_Set_Seed{seed = rd_u64(&r)}
	case:
		return
	}
	if !r.ok || r.pos != len(body) {
		c = nil
		return
	}
	return rid, c, true
}

// The request id of a message whose header is at least readable (>= 16 bytes),
// whatever else is wrong with it; (0, false) otherwise. Used to address the
// ERROR bad_message reply to a malformed command.
command_request_id :: proc "contextless" (bytes: []u8) -> (request_id: u64, ok: bool) {
	if len(bytes) < HEADER_SIZE {return 0, false}
	request_id, _ = endian.get_u64(bytes[8:16], .Little)
	return request_id, true
}

// Returns bytes written, or 0 if buf is too small (or the command is invalid).
encode_command :: proc "contextless" (buf: []u8, request_id: u64, c: Command) -> int {
	w := Writer{b = buf, ok = true}
	switch v in c {
	case Cmd_Hello:
		wr_header(&w, MSG_HELLO, request_id)
		wr_u32(&w, v.protocol_version)
	case Cmd_Load_Synthdef:
		if v.count == 0 {return 0}
		wr_header(&w, MSG_LOAD_SYNTHDEF, request_id)
		wr_u16(&w, v.count)
		d := wr_take(&w, len(v.entries_raw))
		if w.ok {copy(d, v.entries_raw)}
	case Cmd_New_Node:
		// params_raw must hold exactly `count` entries.
		pos := 0
		for _ in 0 ..< v.count {
			if _, eok := next_param_entry(v.params_raw, &pos); !eok {return 0}
		}
		if pos != len(v.params_raw) {return 0}
		wr_header(&w, MSG_NEW_NODE, request_id)
		wr_u64(&w, v.node_id)
		wr_str(&w, v.def_name)
		wr_i64(&w, v.time)
		wr_f64(&w, v.frac)
		wr_u8(&w, 1 if v.has_seed else 0)
		wr_u64(&w, v.seed)
		wr_u16(&w, v.count)
		d := wr_take(&w, len(v.params_raw))
		if w.ok {copy(d, v.params_raw)}
	case Cmd_Set_Param:
		wr_header(&w, MSG_SET_PARAM, request_id)
		wr_u64(&w, v.node_id)
		wr_i64(&w, v.time)
		wr_f64(&w, v.frac)
		if len(v.values_raw) != 8 * int(v.count) {return 0}
		wr_u16(&w, v.index)
		wr_u16(&w, v.count)
		d := wr_take(&w, len(v.values_raw))
		if w.ok {copy(d, v.values_raw)}
	case Cmd_Free_Node:
		wr_header(&w, MSG_FREE_NODE, request_id)
		wr_u64(&w, v.node_id)
		wr_i64(&w, v.time)
		wr_f64(&w, v.frac)
	case Cmd_Render:
		if v.format > 1 {return 0}
		wr_header(&w, MSG_RENDER, request_id)
		wr_i64(&w, v.until)
		wr_str(&w, v.path)
		wr_u8(&w, v.format)
	case Cmd_Quit:
		wr_header(&w, MSG_QUIT, request_id)
	case Cmd_Status:
		wr_header(&w, MSG_STATUS, request_id)
	case Cmd_Set_Seed:
		wr_header(&w, MSG_SET_SEED, request_id)
		wr_u64(&w, v.seed)
	case:
		return 0
	}
	return wr_finish(&w)
}

// ---------------------------------------------------------------- replies

// Returns bytes written, or 0 if buf is too small (or the reply is invalid).
// Reply_Late always carries request_id 0.
encode_reply :: proc "contextless" (buf: []u8, request_id: u64, rep: Reply) -> int {
	w := Writer{b = buf, ok = true}
	switch v in rep {
	case Reply_Ok:
		wr_header(&w, MSG_OK, request_id)
	case Reply_Hello_Ok:
		wr_header(&w, MSG_HELLO_OK, request_id)
		wr_u16(&w, v.client_id)
		wr_u32(&w, v.protocol_version)
		wr_f64(&w, v.sample_rate)
		wr_u32(&w, v.block_size)
		wr_u32(&w, v.num_outputs)
		wr_i64(&w, v.output_latency)
		wr_u32(&w, v.device_latency)
		wr_u32(&w, v.callback_period)
	case Reply_Error:
		wr_header(&w, MSG_ERROR, request_id)
		wr_u16(&w, u16(v.kind))
		wr_u64(&w, v.node_id)
		wr_str(&w, v.message)
	case Reply_Late:
		wr_header(&w, MSG_LATE, 0)
		wr_u64(&w, v.node_id)
		wr_i64(&w, v.late_by)
	case Reply_Status_Ok:
		wr_header(&w, MSG_STATUS_OK, request_id)
		wr_u64(&w, v.callbacks)
		wr_u64(&w, v.late_callbacks)
		wr_u64(&w, v.likely_underruns)
		wr_u64(&w, v.worst_gap_ns)
		wr_u64(&w, v.oversized_callbacks)
		wr_u64(&w, v.late_events)
		wr_u64(&w, v.late_notifications_dropped)
	case:
		return 0
	}
	return wr_finish(&w)
}

// Returns (request_id, reply, ok). ok is false for any malformed message.
decode_reply :: proc "contextless" (bytes: []u8) -> (request_id: u64, rep: Reply, ok: bool) {
	type, rid, body, hok := parse_header(bytes)
	if !hok {return}
	r := Reader{b = body, ok = true}
	switch type {
	case MSG_OK:
		rep = Reply_Ok{}
	case MSG_HELLO_OK:
		h: Reply_Hello_Ok
		h.client_id = rd_u16(&r)
		h.protocol_version = rd_u32(&r)
		h.sample_rate = rd_f64(&r)
		h.block_size = rd_u32(&r)
		h.num_outputs = rd_u32(&r)
		h.output_latency = rd_i64(&r)
		h.device_latency = rd_u32(&r)
		h.callback_period = rd_u32(&r)
		rep = h
	case MSG_ERROR:
		e: Reply_Error
		kind := rd_u16(&r)
		if kind < u16(Error_Kind.bad_message) || kind > u16(Error_Kind.load_check_failed) {return}
		e.kind = Error_Kind(kind)
		e.node_id = rd_u64(&r)
		e.message = rd_str(&r)
		rep = e
	case MSG_LATE:
		l: Reply_Late
		l.node_id = rd_u64(&r)
		l.late_by = rd_i64(&r)
		rep = l
	case MSG_STATUS_OK:
		st: Reply_Status_Ok
		st.callbacks = rd_u64(&r)
		st.late_callbacks = rd_u64(&r)
		st.likely_underruns = rd_u64(&r)
		st.worst_gap_ns = rd_u64(&r)
		st.oversized_callbacks = rd_u64(&r)
		st.late_events = rd_u64(&r)
		st.late_notifications_dropped = rd_u64(&r)
		rep = st
	case:
		return
	}
	if !r.ok || r.pos != len(body) {
		rep = nil
		return
	}
	return rid, rep, true
}
