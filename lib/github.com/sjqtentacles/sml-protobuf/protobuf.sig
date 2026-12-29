(* protobuf.sig

   Protocol Buffers wire-format codec (https://protobuf.dev/programming-guides/encoding/).

   This is a pure encoder/decoder for the binary wire format only -- there is
   no .proto schema compiler. Messages are represented as ordered lists of
   (field number, value) pairs, where each value carries one of the four wire
   types still in use:

     - wire type 0 (Varint)   base-128 varint: int32/64, uint, bool, enum, sint
     - wire type 1 (Fixed64)  8 little-endian bytes: fixed64, sfixed64, double
     - wire type 2 (LenDelim) length-prefixed bytes: string, bytes, messages
     - wire type 5 (Fixed32)  4 little-endian bytes: fixed32, sfixed32, float

   Bytes are carried in `string` values, one octet per character (0..255).
   Varints use `LargeInt.int` so 64-bit field values fit on every platform. *)

signature PROTOBUF =
sig
  datatype wire =
      Varint   of LargeInt.int
    | Fixed64  of Word64.word
    | LenDelim of string
    | Fixed32  of Word32.word

  (* Decode a serialized message into its (field number, value) pairs, in the
     order they appear on the wire. Raises an exception on truncated or
     malformed input, including a field number outside 1 .. 536870911 and a
     varint that does not fit in 64 bits. *)
  val decode : string -> (int * wire) list

  (* Serialize a list of (field number, value) pairs to the wire format.
     Raises `Domain` on a field number outside 1 .. 536870911 or a `Varint`
     value outside -2^63 .. 2^64-1. *)
  val encode : (int * wire) list -> string

  (* ZigZag map signed integers to unsigned so that small-magnitude values
     (positive or negative) encode to small varints. *)
  val zigzagEncode : LargeInt.int -> LargeInt.int
  val zigzagDecode : LargeInt.int -> LargeInt.int

  (* Base-128 varint of a single value (LSB group first, MSB continuation bit).
     Negative values encode as 64-bit two's complement. Raises `Domain` outside
     -2^63 .. 2^64-1. *)
  val encodeVarint : LargeInt.int -> string
  (* Read one varint from the front of a string; SOME (value, bytesConsumed)
     or NONE if the input is empty, the varint is truncated, or it does not fit
     in 64 bits (at most 10 bytes, the 10th at most 0x01). *)
  val decodeVarint : string -> (LargeInt.int * int) option
end
