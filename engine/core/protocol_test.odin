package core

import "core:encoding/endian"
import "core:mem"
import "core:strings"
import "core:testing"

@(private = "file")
VEC_HELLO := [?]u8{
	0x14, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x01, 0x00, 0x00, 0x00,
}

// HELLO_OK (layout from v4), request 1: client 1, version 6, 48000 Hz, block 64, 2 outputs,
// output latency 256, device latency 512, callback period 256.
@(private = "file")
VEC_HELLO_OK_V6 := [?]u8{
	0x36, 0x00, 0x00, 0x00, 0x65, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x01, 0x00,
	0x06, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x70, 0xe7, 0x40,
	0x40, 0x00, 0x00, 0x00,
	0x02, 0x00, 0x00, 0x00,
	0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x02, 0x00, 0x00,
	0x00, 0x01, 0x00, 0x00,
}

// STATUS, request 5 (no payload).
@(private = "file")
VEC_STATUS := [?]u8{
	0x10, 0x00, 0x00, 0x00, 0x08, 0x00, 0x00, 0x00, 0x05, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
}

// STATUS_OK, request 5: callbacks 1, late_callbacks 2, likely_underruns 3,
// worst_gap_ns 0x0102030405060708, oversized_callbacks 5, late_events 6,
// late_notifications_dropped 7.
@(private = "file")
VEC_STATUS_OK := [?]u8{
	0x48, 0x00, 0x00, 0x00, 0x68, 0x00, 0x00, 0x00, 0x05, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01,
	0x05, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x06, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x07, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
}

@(private = "file")
VEC_FREE_NODE := [?]u8{
	0x28, 0x00, 0x00, 0x00, 0x05, 0x00, 0x00, 0x00, 0x07, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0xa0, 0x0f, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
}

// NEW_NODE (v7), request 9: node 0x0001000000000001, "test-tone", time 100,
// frac 0.5, no seed (has_seed 0, seed 0), one parameter entry: index 0,
// count 1, value 220.
@(private = "file")
VEC_NEW_NODE := [?]u8{
	0x4a, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x09, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x01, 0x00, 0x09, 0x00, 0x74, 0x65, 0x73, 0x74, 0x2d, 0x74,
	0x6f, 0x6e, 0x65, 0x64, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0xe0, 0x3f,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x01, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80, 0x6b,
	0x40,
}

// NEW_NODE (v7), request 3: node 2, "ap", time -1, frac 0, seed
// 0x0807060504030201 (has_seed 1), two entries: index 1 with count 3 (10,
// 20, 30), then index 0 with count 0 (an empty array).
@(private = "file")
VEC_NEW_NODE_ARRAY := [?]u8{
	0x57, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x03, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x02, 0x00, 0x61, 0x70,
	0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x01,
	0x01, 0x02, 0x03, 0x04, 0x05, 0x06, 0x07, 0x08,
	0x02, 0x00,
	0x01, 0x00, 0x03, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x24, 0x40,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x34, 0x40,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x3e, 0x40,
	0x00, 0x00, 0x00, 0x00,
}

// SET_PARAM (v6), request 4: node 2, time 480, frac 0.25, index 1, count 2 (5, 6).
@(private = "file")
VEC_SET_PARAM_ARRAY := [?]u8{
	0x3c, 0x00, 0x00, 0x00, 0x04, 0x00, 0x00, 0x00, 0x04, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0xe0, 0x01, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0xd0, 0x3f,
	0x01, 0x00, 0x02, 0x00,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x14, 0x40,
	0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x18, 0x40,
}

@(test)
test_decode_hello :: proc(t: ^testing.T) {
	rid, c, ok := decode_command(VEC_HELLO[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 1)
	h, is_hello := c.(Cmd_Hello)
	testing.expect(t, is_hello)
	testing.expect_value(t, h.protocol_version, 1)
}

@(test)
test_decode_free_node :: proc(t: ^testing.T) {
	rid, c, ok := decode_command(VEC_FREE_NODE[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 7)
	f, is_free := c.(Cmd_Free_Node)
	testing.expect(t, is_free)
	testing.expect_value(t, f.node_id, 0x0001000000000002)
	testing.expect_value(t, f.time, 4000)
	testing.expect_value(t, f.frac, 0.0)
}

@(test)
test_decode_new_node :: proc(t: ^testing.T) {
	rid, c, ok := decode_command(VEC_NEW_NODE[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 9)
	n, is_new := c.(Cmd_New_Node)
	testing.expect(t, is_new)
	testing.expect_value(t, n.node_id, 0x0001000000000001)
	testing.expect_value(t, n.def_name, "test-tone")
	testing.expect_value(t, n.time, 100)
	testing.expect_value(t, n.frac, 0.5)
	testing.expect_value(t, n.has_seed, false)
	testing.expect_value(t, n.seed, 0)
	testing.expect_value(t, n.count, 1)
	pos := 0
	e, eok := next_param_entry(n.params_raw, &pos)
	testing.expect(t, eok)
	testing.expect_value(t, e.index, 0)
	testing.expect_value(t, e.count, 1)
	testing.expect_value(t, param_entry_value(e.values_raw, 0), 220.0)
	testing.expect_value(t, pos, len(n.params_raw))
}

@(test)
test_decode_rejects_truncated :: proc(t: ^testing.T) {
	vecs := [5][]u8{VEC_HELLO[:], VEC_FREE_NODE[:], VEC_NEW_NODE[:], VEC_NEW_NODE_ARRAY[:], VEC_SET_PARAM_ARRAY[:]}
	for v in vecs {
		_, _, ok := decode_command(v[:len(v) - 1])
		testing.expect(t, !ok)
		// Every shorter prefix is also rejected.
		for n in 0 ..< len(v) {
			_, _, ok2 := decode_command(v[:n])
			testing.expect(t, !ok2)
		}
	}
}

@(test)
test_decode_rejects_malformed :: proc(t: ^testing.T) {
	// Extra trailing byte with unchanged size field.
	extra: [len(VEC_HELLO) + 1]u8
	copy(extra[:], VEC_HELLO[:])
	_, _, ok := decode_command(extra[:])
	testing.expect(t, !ok)

	// Unknown type.
	bad := VEC_HELLO
	bad[4] = 0x63
	_, _, ok = decode_command(bad[:])
	testing.expect(t, !ok)

	// Reply type is not a command, and vice versa.
	bad[4] = 100
	_, _, ok = decode_command(bad[:])
	testing.expect(t, !ok)

	// NEW_NODE whose count claims more entries than present.
	nn := VEC_NEW_NODE
	nn[len(VEC_NEW_NODE) - 12 - 2] = 2
	_, _, ok = decode_command(nn[:])
	testing.expect(t, !ok)
	// An entry whose count claims more values than present, or fewer (bytes left over).
	nn = VEC_NEW_NODE
	nn[len(VEC_NEW_NODE) - 8 - 2] = 2
	_, _, ok = decode_command(nn[:])
	testing.expect(t, !ok)
	nn[len(VEC_NEW_NODE) - 8 - 2] = 0
	_, _, ok = decode_command(nn[:])
	testing.expect(t, !ok)
	// SET_PARAM whose count disagrees with its values.
	sp := VEC_SET_PARAM_ARRAY
	sp[len(VEC_SET_PARAM_ARRAY) - 16 - 2] = 3
	_, _, ok = decode_command(sp[:])
	testing.expect(t, !ok)
	sp[len(VEC_SET_PARAM_ARRAY) - 16 - 2] = 1
	_, _, ok = decode_command(sp[:])
	testing.expect(t, !ok)

	// NEW_NODE string length running off the end.
	nn = VEC_NEW_NODE
	nn[24] = 0xff
	_, _, ok = decode_command(nn[:])
	testing.expect(t, !ok)

	// Size below header size.
	small: [8]u8
	small[0] = 8
	_, _, ok = decode_command(small[:])
	testing.expect(t, !ok)

	// RENDER format must be 0 or 1.
	buf: [64]u8
	n := encode_command(buf[:], 1, Cmd_Render{until = 10, path = "a.wav", format = 1})
	testing.expect(t, n > 0)
	_, _, ok = decode_command(buf[:n])
	testing.expect(t, ok)
	buf[n - 1] = 2
	_, _, ok = decode_command(buf[:n])
	testing.expect(t, !ok)
}

@(test)
test_encode_command_matches_vectors :: proc(t: ^testing.T) {
	buf: [128]u8
	vecs := [5][]u8{VEC_HELLO[:], VEC_FREE_NODE[:], VEC_NEW_NODE[:], VEC_NEW_NODE_ARRAY[:], VEC_SET_PARAM_ARRAY[:]}
	for v in vecs {
		rid, c, ok := decode_command(v)
		testing.expect(t, ok)
		n := encode_command(buf[:], rid, c)
		testing.expect_value(t, n, len(v))
		testing.expect(t, string(buf[:n]) == string(v))
	}
}

@(test)
test_encode_error_roundtrip :: proc(t: ^testing.T) {
	buf: [64]u8
	n := encode_reply(buf[:], 5, Reply_Error{kind = .unknown_node, node_id = 3, message = "no such node"})
	testing.expect_value(t, n, 16 + 2 + 8 + 2 + 12)
	testing.expect_value(t, int(buf[0]), n)
	testing.expect_value(t, int(buf[4]), MSG_ERROR)
	rid, r, ok := decode_reply(buf[:n])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 5)
	e, is_err := r.(Reply_Error)
	testing.expect(t, is_err)
	testing.expect_value(t, e.kind, Error_Kind.unknown_node)
	testing.expect_value(t, u16(e.kind), 5)
	testing.expect_value(t, e.node_id, 3)
	testing.expect_value(t, e.message, "no such node")
}

@(test)
test_roundtrip_all :: proc(t: ^testing.T) {
	buf: [256]u8

	params: [24]u8
	p1 := [1]f64{220.0}
	p2 := [1]f64{-1.5}
	testing.expect_value(t, put_param_entry(params[:], put_param_entry(params[:], 0, 0, p1[:]), 7, p2[:]), 24)

	cmds := [?]Command{
		Cmd_Hello{protocol_version = 1},
		Cmd_Load_Synthdef{count = 1, entries_raw = []u8{0, 0, 0, 0, 0, 0}},
		Cmd_New_Node{node_id = 0x0002000000000005, def_name = "x", time = -1, frac = 0.25, count = 2, params_raw = params[:]},
		Cmd_New_Node{node_id = 1, def_name = "", time = 0, frac = 0, count = 0, params_raw = nil},
		Cmd_New_Node{node_id = 1, def_name = "s", has_seed = true, seed = max(u64), count = 0, params_raw = nil},
		Cmd_Set_Seed{seed = 0},
		Cmd_Set_Seed{seed = max(u64)},
		set_cmd(9, 3, 1e9, time = 123456789),
		set_cmd_values(9, 3, {1, 2, 3, 4}),
		set_cmd_values(9, 3, {}),
		Cmd_Free_Node{node_id = 9, time = -1, frac = 0},
		Cmd_Render{until = 48000, path = "out.wav", format = 0},
		Cmd_Render{until = 1, path = "", format = 1},
		Cmd_Quit{},
		Cmd_Status{},
	}
	for c, i in cmds {
		rid := u64(1000 + i)
		n := encode_command(buf[:], rid, c)
		testing.expect(t, n >= HEADER_SIZE)
		rid2, c2, ok := decode_command(buf[:n])
		testing.expect(t, ok)
		testing.expect_value(t, rid2, rid)
		// Compare by re-encoding (slices differ in address, bytes must match).
		buf2: [256]u8
		n2 := encode_command(buf2[:], rid2, c2)
		testing.expect_value(t, n2, n)
		testing.expect(t, string(buf2[:n2]) == string(buf[:n]))
		testing.expect_value(t, type_of(c) == type_of(c2), true)
	}
	// Spot-check field fidelity on the two-param NEW_NODE.
	{
		n := encode_command(buf[:], 1, cmds[2])
		_, c2, _ := decode_command(buf[:n])
		nn := c2.(Cmd_New_Node)
		testing.expect_value(t, nn.def_name, "x")
		testing.expect_value(t, nn.time, -1)
		pos := 0
		next_param_entry(nn.params_raw, &pos)
		e1, ok1 := next_param_entry(nn.params_raw, &pos)
		testing.expect(t, ok1)
		testing.expect_value(t, e1.index, 7)
		testing.expect_value(t, e1.count, 1)
		testing.expect_value(t, param_entry_value(e1.values_raw, 0), -1.5)
	}

	replies := [?]Reply{
		Reply_Ok{},
		Reply_Hello_Ok{client_id = 3, protocol_version = 1, sample_rate = 48000, block_size = 64, num_outputs = 2, output_latency = 128, device_latency = 99, callback_period = 7},
		Reply_Status_Ok{callbacks = 1, late_callbacks = 2, likely_underruns = 3, worst_gap_ns = max(u64), oversized_callbacks = 5, late_events = 6, late_notifications_dropped = 7},
		Reply_Error{kind = .bad_message, node_id = 0, message = ""},
		Reply_Error{kind = .io_error, node_id = 42, message = "disk full"},
		Reply_Error{kind = .invalid_argument, node_id = 0, message = "entry 0"},
		Reply_Error{kind = .array_pool_full, node_id = 3, message = "array pool full"},
		Reply_Error{kind = .load_check_failed, node_id = 1, message = "unstable at 22050 Hz"},
		Reply_Late{node_id = 7, late_by = 96},
	}
	for r, i in replies {
		rid := u64(50 + i)
		n := encode_reply(buf[:], rid, r)
		testing.expect(t, n >= HEADER_SIZE)
		rid2, r2, ok := decode_reply(buf[:n])
		testing.expect(t, ok)
		want := rid
		if _, is_late := r.(Reply_Late); is_late {
			want = 0
		}
		testing.expect_value(t, rid2, want)
		testing.expect(t, r == r2 || reply_bytes_equal(r, r2))
	}
}

// Replies containing strings compare by value of the string contents,
// which `==` on a union already does; this is a fallback for clarity.
@(private = "file")
reply_bytes_equal :: proc(a, b: Reply) -> bool {
	ea, ok_a := a.(Reply_Error)
	eb, ok_b := b.(Reply_Error)
	if ok_a && ok_b {
		return ea.kind == eb.kind && ea.node_id == eb.node_id && ea.message == eb.message
	}
	return false
}

@(test)
test_encode_too_small :: proc(t: ^testing.T) {
	params: [12]u8
	p1 := [1]f64{220.0}
	put_param_entry(params[:], 0, 0, p1[:])
	cmds := [?]Command{
		Cmd_Hello{protocol_version = 1},
		Cmd_Load_Synthdef{count = 1, entries_raw = []u8{0, 0, 0, 0, 0, 0}},
		Cmd_New_Node{node_id = 1, def_name = "test-tone", time = 1, frac = 0, count = 1, params_raw = params[:]},
		set_cmd(1, 0, 1, time = 1),
		Cmd_Free_Node{node_id = 1},
		Cmd_Render{until = 1, path = "p", format = 0},
		Cmd_Quit{},
		Cmd_Status{},
	}
	replies := [?]Reply{
		Reply_Ok{},
		Reply_Hello_Ok{client_id = 1, protocol_version = 1},
		Reply_Status_Ok{callbacks = 1},
		Reply_Error{kind = .bad_param, node_id = 2, message = "oops"},
		Reply_Late{node_id = 1, late_by = 1},
	}
	SENTINEL :: 0xAA
	for c in cmds {
		full: [128]u8
		need := encode_command(full[:], 1, c)
		testing.expect(t, need > 0)
		for small in 0 ..< need {
			buf: [128]u8
			for &b in buf do b = SENTINEL
			testing.expect_value(t, encode_command(buf[:small], 1, c), 0)
			for b in buf[small:] do testing.expect_value(t, b, SENTINEL)
		}
	}
	for r in replies {
		full: [128]u8
		need := encode_reply(full[:], 1, r)
		testing.expect(t, need > 0)
		for small in 0 ..< need {
			buf: [128]u8
			for &b in buf do b = SENTINEL
			testing.expect_value(t, encode_reply(buf[:small], 1, r), 0)
			for b in buf[small:] do testing.expect_value(t, b, SENTINEL)
		}
	}
}

@(test)
test_command_request_id :: proc(t: ^testing.T) {
	buf: [64]u8
	n := encode_command(buf[:], 0x1122334455667788, Cmd_Hello{protocol_version = 1})
	rid, ok := command_request_id(buf[:n - 1]) // malformed (truncated) but the header is readable
	testing.expect(t, ok)
	testing.expect_value(t, rid, 0x1122334455667788)
	_, ok = command_request_id(buf[:HEADER_SIZE - 1])
	testing.expect(t, !ok)
}

@(test)
test_load_and_new_node_layouts :: proc(t: ^testing.T) {
	// The v3 LOAD_SYNTHDEF layout is unchanged in v6; NEW_NODE's entries gained a count in v6.
	buf: [256]u8

	lc, made := make_load_cmd(
		{{"/cache/0b41c2/synth.dylib", "0b41c2", "test-tone"}, {"/cache/0b41c2/synth.dylib", "7e57b0", "other"}},
		context.temp_allocator,
	)
	testing.expect(t, made)
	n := encode_command(buf[:], 7, lc)
	// header 16 + count 2 + 2 * ((2 + 25) + (2 + 6) + (2 + len(name)))
	testing.expect_value(t, n, HEADER_SIZE + 2 + (27 + 8 + 11) + (27 + 8 + 7))
	rid, c, ok := decode_command(buf[:n])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 7)
	l, is_load := c.(Cmd_Load_Synthdef)
	testing.expect(t, is_load)
	testing.expect_value(t, l.count, 2)
	pos := 0
	e0, ok0 := next_load_entry(l, &pos)
	testing.expect(t, ok0)
	testing.expect_value(t, e0, Load_Entry{"/cache/0b41c2/synth.dylib", "0b41c2", "test-tone"})
	e1, ok1 := next_load_entry(l, &pos)
	testing.expect(t, ok1)
	testing.expect_value(t, e1, Load_Entry{"/cache/0b41c2/synth.dylib", "7e57b0", "other"})
	testing.expect_value(t, pos, len(l.entries_raw))
	_, more := next_load_entry(l, &pos)
	testing.expect(t, !more)
	// A v2 LOAD_SYNTHDEF (path, name, no count) is malformed, and so are a zero
	// count, a count larger than the entries, and trailing bytes.
	{
		bad: [128]u8
		m := encode_command(bad[:], 7, lc)
		endian.put_u16(bad[HEADER_SIZE:HEADER_SIZE + 2], .Little, 0)
		_, _, ok_zero := decode_command(bad[:m])
		testing.expect(t, !ok_zero)
		endian.put_u16(bad[HEADER_SIZE:HEADER_SIZE + 2], .Little, 3)
		_, _, ok_many := decode_command(bad[:m])
		testing.expect(t, !ok_many)
		endian.put_u16(bad[HEADER_SIZE:HEADER_SIZE + 2], .Little, 1) // the second entry is left over
		_, _, ok_left := decode_command(bad[:m])
		testing.expect(t, !ok_left)
		testing.expect_value(t, encode_command(bad[:], 7, Cmd_Load_Synthdef{}), 0)
		_, no_entries := make_load_cmd({})
		testing.expect(t, !no_entries)
	}

	n = encode_command(buf[:], 8, Cmd_New_Node{node_id = 42, def_name = "test-tone", time = 100, frac = 0.25, count = 1, params_raw = scalar_entry(3, 0.5)})
	rid, c, ok = decode_command(buf[:n])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 8)
	nn, is_new := c.(Cmd_New_Node)
	testing.expect(t, is_new)
	testing.expect_value(t, nn.node_id, 42)
	testing.expect_value(t, nn.def_name, "test-tone")
	testing.expect_value(t, nn.time, 100)
	testing.expect_value(t, nn.frac, 0.25)
	pos = 0
	p0, pok := next_param_entry(nn.params_raw, &pos)
	testing.expect(t, pok)
	testing.expect_value(t, p0.index, 3)
	testing.expect_value(t, p0.count, 1)
	testing.expect_value(t, param_entry_value(p0.values_raw, 0), 0.5)
	// An entry's count must match the entries: encode refuses params_raw that does not.
	testing.expect_value(t, encode_command(buf[:], 8, Cmd_New_Node{node_id = 42, def_name = "x", count = 2, params_raw = scalar_entry(3, 0.5)}), 0)
	testing.expect_value(t, encode_command(buf[:], 8, Cmd_Set_Param{node_id = 42, count = 2, values_raw = make([]u8, 8, context.temp_allocator)}), 0)
}

@(test)
test_hello_old_versions_refused :: proc(t: ^testing.T) {
	tr: mem.Tracking_Allocator
	context.allocator = track_begin(&tr)
	defer track_end(t, &tr)
	h: Harness
	harness_init(&h)
	defer harness_destroy(&h)

	control_handle_command(&h.c, 1, Cmd_Hello{protocol_version = 1})
	expect_error(t, &h, 1, .protocol_version, 0)
	control_handle_command(&h.c, 2, Cmd_Hello{protocol_version = 2})
	expect_error(t, &h, 2, .protocol_version, 0)
	control_handle_command(&h.c, 3, Cmd_Hello{protocol_version = 3})
	expect_error(t, &h, 3, .protocol_version, 0)
	control_handle_command(&h.c, 4, Cmd_Hello{protocol_version = 4})
	expect_error(t, &h, 4, .protocol_version, 0)
	control_handle_command(&h.c, 5, Cmd_Hello{protocol_version = 5})
	if msg, eok := expect_error(t, &h, 5, .protocol_version, 0); eok {
		testing.expectf(t, strings.contains(msg, "client speaks 5, engine speaks 8"), "message %q", msg)
	}
	control_handle_command(&h.c, 6, Cmd_Hello{protocol_version = 6})
	if msg, eok := expect_error(t, &h, 6, .protocol_version, 0); eok {
		testing.expectf(t, strings.contains(msg, "client speaks 6, engine speaks 8"), "message %q", msg)
	}
	control_handle_command(&h.c, 7, Cmd_Hello{protocol_version = 7})
	if msg, eok := expect_error(t, &h, 7, .protocol_version, 0); eok {
		testing.expectf(t, strings.contains(msg, "client speaks 7, engine speaks 8"), "message %q", msg)
	}
	control_handle_command(&h.c, 8, Cmd_Hello{protocol_version = 8})
	r, ok := last_reply(t, &h, 8)
	if ok {
		hello, is_hello := r.(Reply_Hello_Ok)
		testing.expect(t, is_hello)
		testing.expect_value(t, hello.protocol_version, 8)
	}
}

@(test)
test_protocol_v6 :: proc(t: ^testing.T) {
	testing.expect_value(t, PROTOCOL_VERSION, 8)
	testing.expect_value(t, MSG_STATUS, 8)
	testing.expect_value(t, MSG_STATUS_OK, 104)
	buf: [128]u8

	// HELLO_OK: device_latency and callback_period follow output_latency.
	rid, r, ok := decode_reply(VEC_HELLO_OK_V6[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 1)
	testing.expect_value(t, r, Reply(Reply_Hello_Ok{
		client_id = 1, protocol_version = 6, sample_rate = 48000, block_size = 64, num_outputs = 2,
		output_latency = 256, device_latency = 512, callback_period = 256,
	}))
	n := encode_reply(buf[:], 1, r)
	testing.expect(t, string(buf[:n]) == string(VEC_HELLO_OK_V6[:]))
	// A v3 HELLO_OK (no device latency or period) is malformed.
	v3 := VEC_HELLO_OK_V6
	v3[0] = 0x2e
	_, _, ok = decode_reply(v3[:0x2e])
	testing.expect(t, !ok)

	// STATUS: no payload; one byte of payload is malformed.
	c: Command
	rid, c, ok = decode_command(VEC_STATUS[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 5)
	_, is_status := c.(Cmd_Status)
	testing.expect(t, is_status)
	n = encode_command(buf[:], 5, Cmd_Status{})
	testing.expect(t, string(buf[:n]) == string(VEC_STATUS[:]))
	{
		long: [17]u8
		copy(long[:], VEC_STATUS[:])
		long[0] = 17
		_, _, lok := decode_command(long[:])
		testing.expect(t, !lok)
	}

	// STATUS_OK: seven u64 fields in order.
	rid, r, ok = decode_reply(VEC_STATUS_OK[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 5)
	testing.expect_value(t, r, Reply(Reply_Status_Ok{
		callbacks = 1, late_callbacks = 2, likely_underruns = 3, worst_gap_ns = 0x0102030405060708,
		oversized_callbacks = 5, late_events = 6, late_notifications_dropped = 7,
	}))
	n = encode_reply(buf[:], 5, r)
	testing.expect(t, string(buf[:n]) == string(VEC_STATUS_OK[:]))
	short := VEC_STATUS_OK
	short[0] = 0x40
	_, _, ok = decode_reply(short[:0x40])
	testing.expect(t, !ok)
}

@(test)
test_protocol_v6_array_entries :: proc(t: ^testing.T) {
	// NEW_NODE: an array entry of count 3, then an empty one.
	rid, c, ok := decode_command(VEC_NEW_NODE_ARRAY[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 3)
	n, is_new := c.(Cmd_New_Node)
	if !testing.expect(t, is_new) {return}
	testing.expect_value(t, n.has_seed, true)
	testing.expect_value(t, n.seed, 0x0807060504030201)
	testing.expect_value(t, n.count, 2)
	pos := 0
	e0, ok0 := next_param_entry(n.params_raw, &pos)
	testing.expect(t, ok0)
	testing.expect_value(t, e0.index, 1)
	testing.expect_value(t, e0.count, 3)
	testing.expect_value(t, param_entry_value(e0.values_raw, 0), 10.0)
	testing.expect_value(t, param_entry_value(e0.values_raw, 1), 20.0)
	testing.expect_value(t, param_entry_value(e0.values_raw, 2), 30.0)
	e1, ok1 := next_param_entry(n.params_raw, &pos)
	testing.expect(t, ok1)
	testing.expect_value(t, e1.index, 0)
	testing.expect_value(t, e1.count, 0)
	testing.expect_value(t, len(e1.values_raw), 0)
	testing.expect_value(t, pos, len(n.params_raw))

	// The same message built with put_param_entry encodes to the vector.
	raw: [PARAM_ENTRY_HEADER + 3 * 8 + PARAM_ENTRY_HEADER]u8
	vs := [3]f64{10, 20, 30}
	end := put_param_entry(raw[:], put_param_entry(raw[:], 0, 1, vs[:]), 0, {})
	testing.expect_value(t, end, len(raw))
	buf: [128]u8
	m := encode_command(buf[:], 3, Cmd_New_Node{
		node_id = 2, def_name = "ap", time = -1, has_seed = true, seed = 0x0807060504030201, count = 2, params_raw = raw[:],
	})
	testing.expect(t, string(buf[:m]) == string(VEC_NEW_NODE_ARRAY[:]))
	// put_param_entry refuses an entry that does not fit.
	testing.expect_value(t, put_param_entry(raw[:5], 0, 1, vs[:]), -1)

	// SET_PARAM with count 2.
	rid, c, ok = decode_command(VEC_SET_PARAM_ARRAY[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 4)
	sp, is_set := c.(Cmd_Set_Param)
	if !testing.expect(t, is_set) {return}
	testing.expect_value(t, sp.node_id, 2)
	testing.expect_value(t, sp.time, 480)
	testing.expect_value(t, sp.frac, 0.25)
	testing.expect_value(t, sp.index, 1)
	testing.expect_value(t, sp.count, 2)
	testing.expect_value(t, param_entry_value(sp.values_raw, 0), 5.0)
	testing.expect_value(t, param_entry_value(sp.values_raw, 1), 6.0)
	m = encode_command(buf[:], 4, set_cmd_values(2, 1, {5, 6}, time = 480))
	testing.expect(t, m > 0)
	// The frac differs (0 here, 0.25 in the vector): patch it, then compare.
	buf[32 + 6] = 0xd0
	buf[32 + 7] = 0x3f
	testing.expect(t, string(buf[:m]) == string(VEC_SET_PARAM_ARRAY[:]))
}

// Protocol v7: SET_SEED (type 9) carries the global seed, a u64; NEW_NODE's
// has_seed is a u8 that must be 0 or 1, and its seed is sent either way.
@(private = "file")
VEC_SET_SEED := [?]u8{
	0x18, 0x00, 0x00, 0x00, 0x09, 0x00, 0x00, 0x00, 0x0b, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
	0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff,
}

@(test)
test_protocol_v7_seeds :: proc(t: ^testing.T) {
	testing.expect_value(t, MSG_SET_SEED, 9)
	rid, c, ok := decode_command(VEC_SET_SEED[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 11)
	ss, is_set_seed := c.(Cmd_Set_Seed)
	testing.expect(t, is_set_seed)
	testing.expect_value(t, ss.seed, max(u64))
	buf: [128]u8
	n := encode_command(buf[:], 11, Cmd_Set_Seed{seed = max(u64)})
	testing.expect(t, string(buf[:n]) == string(VEC_SET_SEED[:]))
	// A truncated or overlong SET_SEED is malformed.
	_, _, ok = decode_command(VEC_SET_SEED[:23])
	testing.expect(t, !ok)
	// has_seed 2 is malformed.
	bad := VEC_NEW_NODE_ARRAY
	bad[44] = 2
	_, _, ok = decode_command(bad[:])
	testing.expect(t, !ok)
}

// Protocol v8: the error kind load_check_failed (11), a stability check that
// failed; node_id is the index of the failing LOAD entry. The next kind up is
// refused.
@(test)
test_load_check_failed_reply_vector :: proc(t: ^testing.T) {
	vec := [?]u8{
		0x1f, 0x00, 0x00, 0x00, 0x66, 0x00, 0x00, 0x00, 0x09, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x0b, 0x00,
		0x02, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00,
		0x03, 0x00, 0x62, 0x61, 0x64,
	}
	reply := Reply(Reply_Error{kind = .load_check_failed, node_id = 2, message = "bad"})
	buf: [64]u8
	n := encode_reply(buf[:], 9, reply)
	testing.expect(t, string(buf[:n]) == string(vec[:]))
	rid, r, ok := decode_reply(vec[:])
	testing.expect(t, ok)
	testing.expect_value(t, rid, 9)
	testing.expect(t, r == reply)
	vec[16] = 0x0c
	_, _, ok = decode_reply(vec[:])
	testing.expect(t, !ok, "error kind 12 was accepted")
}
