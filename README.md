# sml-protobuf

[![CI](https://github.com/sjqtentacles/sml-protobuf/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-protobuf/actions/workflows/ci.yml)

Protocol Buffers **wire-format** codec for Standard ML: varints, ZigZag,
length-delimited bytes, and fixed32/fixed64 little-endian fields.

`sml-protobuf` encodes and decodes the protobuf [binary wire
format](https://protobuf.dev/programming-guides/encoding/) directly -- there is
no `.proto` schema compiler. A message is just an ordered list of
`(field number, value)` pairs, which makes the library a small, predictable
building block for talking to gRPC/protobuf services or persisting compact
binary records. Everything is pure Standard ML over the Basis library, with no
dependencies, no FFI, and no clock or threads.

Verified against the golden vectors from the protobuf encoding guide on
**MLton** and **Poly/ML**; the suite produces byte-for-byte identical output
across both.

## Wire types

| Constructor | Wire type | Used for |
| --- | --- | --- |
| `Varint of LargeInt.int` | 0 | int32/64, uint, bool, enum, sint (via ZigZag) |
| `Fixed64 of Word64.word` | 1 | fixed64, sfixed64, double |
| `LenDelim of string`     | 2 | string, bytes, embedded messages, packed fields |
| `Fixed32 of Word32.word` | 5 | fixed32, sfixed32, float |

Bytes are carried in `string` values, one octet per character (0..255).
Varints use `LargeInt.int` so full 64-bit field values fit on every platform.

## API

```sml
structure Protobuf : sig
  datatype wire =
      Varint   of LargeInt.int
    | Fixed64  of Word64.word
    | LenDelim of string
    | Fixed32  of Word32.word

  val decode : string -> (int * wire) list     (* field number * value, in order *)
  val encode : (int * wire) list -> string

  val zigzagEncode : LargeInt.int -> LargeInt.int
  val zigzagDecode : LargeInt.int -> LargeInt.int

  val encodeVarint : LargeInt.int -> string
  val decodeVarint : string -> (LargeInt.int * int) option  (* value, bytes consumed *)
end
```

`encode` and `encodeVarint` raise `Domain` on a field number outside
1 .. 536870911 or a varint outside -2^63 .. 2^64-1. `decode` raises on such field
numbers, on varints that do not fit in 64 bits, and on truncated input;
`decodeVarint` returns `NONE` for a truncated or oversized varint.

### Example

```sml
(* { 1: 150, 2: "testing" } *)
val msg   = [ (1, Protobuf.Varint 150), (2, Protobuf.LenDelim "testing") ]
val bytes = Protobuf.encode msg
(* 08 96 01 12 07 74 65 73 74 69 6E 67 *)

val fields = Protobuf.decode bytes
(* [ (1, Varint 150), (2, LenDelim "testing") ] *)

(* signed integers travel through ZigZag *)
val n = Protobuf.zigzagDecode (Protobuf.zigzagEncode ~2)   (* ~2 *)
```

See [`examples/demo.sml`](examples/demo.sml) for a runnable program:

```sh
make example
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-protobuf
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-protobuf/protobuf.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-protobuf/
  protobuf.sig     PROTOBUF signature
  protobuf.sml     wire-format codec
  sources.mlb      ordered source list
  protobuf.mlb     public basis
examples/
  demo.sml         encode/print-hex/decode round-trip
test/
  harness.sml  shared assertion harness
  test.sml     golden-vector and limit suite (74 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

74 deterministic checks covering the protobuf encoding-guide golden vectors:
varint (`1`, `300`, `0`, `150`), ZigZag (`0,-1,1,-2,2` plus a large +/- round
trip), tag+varint (`field #1 = 150` -> `08 96 01`), length-delimited
(`field #2 = "testing"` -> `12 07 "testing"`), little-endian fixed32/fixed64,
multi-byte tags, full message `encode`/`decode` round trips, and the 64-bit varint
and field-number limits. Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
