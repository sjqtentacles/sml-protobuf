(* Tests for sml-protobuf: Protocol Buffers wire-format codec.

   Golden vectors are taken from the protobuf encoding guide
   (https://protobuf.dev/programming-guides/encoding/). Bytes are written as
   integer lists and compared as strings (one octet per character). *)

structure ProtobufTests =
struct
  open Harness
  open Protobuf

  (* Build a byte string from a list of 0..255 integers. *)
  fun bytes (xs : int list) : string = String.implode (List.map Char.chr xs)

  (* Compare two LargeInt values via boolean equality. *)
  fun eqLI name (e : LargeInt.int, a : LargeInt.int) =
    check (name ^ " (" ^ LargeInt.toString e ^ " = " ^ LargeInt.toString a ^ ")") (e = a)

  fun run () =
    let
      val () = section "encodeVarint (golden vectors)"
      val () = checkString "1"   (bytes [0x01],       encodeVarint 1)
      val () = checkString "300" (bytes [0xAC, 0x02], encodeVarint 300)
      val () = checkString "0"   (bytes [0x00],       encodeVarint 0)
      val () = checkString "150" (bytes [0x96, 0x01], encodeVarint 150)

      val () = section "decodeVarint"
      val () = check "150 -> SOME (150, 2)"
                 (decodeVarint (bytes [0x96, 0x01]) = SOME (150, 2))
      val () = check "300 -> SOME (300, 2)"
                 (decodeVarint (bytes [0xAC, 0x02]) = SOME (300, 2))
      val () = check "1 -> SOME (1, 1)"
                 (decodeVarint (bytes [0x01]) = SOME (1, 1))
      val () = check "trailing bytes ignored (reports consumed)"
                 (decodeVarint (bytes [0x96, 0x01, 0xFF, 0xFF]) = SOME (150, 2))
      val () = check "empty -> NONE" (decodeVarint "" = NONE)
      val () = check "truncated continuation -> NONE"
                 (decodeVarint (bytes [0x96]) = NONE)
      val () = check "varint roundtrip 624485"
                 (decodeVarint (encodeVarint 624485) = SOME (624485, 3))

      val () = section "zigzag (golden vectors)"
      val () = eqLI "enc 0"  (0, zigzagEncode 0)
      val () = eqLI "enc -1" (1, zigzagEncode ~1)
      val () = eqLI "enc 1"  (2, zigzagEncode 1)
      val () = eqLI "enc -2" (3, zigzagEncode ~2)
      val () = eqLI "enc 2"  (4, zigzagEncode 2)
      val () = eqLI "dec 0"  (0, zigzagDecode 0)
      val () = eqLI "dec 1"  (~1, zigzagDecode 1)
      val () = eqLI "dec 2"  (1, zigzagDecode 2)
      val () = eqLI "dec 3"  (~2, zigzagDecode 3)
      val () = eqLI "dec 4"  (2, zigzagDecode 4)

      val () = section "zigzag roundtrip"
      val sample : LargeInt.int list =
        [0, 1, ~1, 2, ~2, 127, ~128, 1000000, ~1000000,
         2147483647, ~2147483648,
         9223372036854775807, ~9223372036854775808]
      val () =
        List.app
          (fn n => eqLI ("roundtrip " ^ LargeInt.toString n)
                        (n, zigzagDecode (zigzagEncode n)))
          sample

      val () = section "tag + varint field (golden vectors)"
      (* field #1, varint 150 -> 0x08 0x96 0x01 *)
      val () = checkString "field #1 varint 150"
                 (bytes [0x08, 0x96, 0x01], encode [(1, Varint 150)])
      val () = check "decode field #1 varint 150"
                 (decode (bytes [0x08, 0x96, 0x01]) = [(1, Varint 150)])

      val () = section "length-delimited field (golden vectors)"
      (* field #2, string "testing" -> 0x12 0x07 "testing" *)
      val () = checkString "field #2 \"testing\""
                 (bytes [0x12, 0x07] ^ "testing", encode [(2, LenDelim "testing")])
      val () = check "decode field #2 \"testing\""
                 (decode (bytes [0x12, 0x07] ^ "testing") = [(2, LenDelim "testing")])
      val () = checkString "empty string field"
                 (bytes [0x12, 0x00], encode [(2, LenDelim "")])

      val () = section "fixed32 / fixed64 (little-endian)"
      (* field #5 fixed32 0x12345678 -> 0x2D 78 56 34 12 *)
      val () = checkString "field #5 fixed32"
                 (bytes [0x2D, 0x78, 0x56, 0x34, 0x12],
                  encode [(5, Fixed32 0wx12345678)])
      val () = check "decode field #5 fixed32"
                 (decode (bytes [0x2D, 0x78, 0x56, 0x34, 0x12])
                    = [(5, Fixed32 0wx12345678)])
      (* field #6 fixed64 0x0102030405060708 -> 0x31 08 07 06 05 04 03 02 01 *)
      val () = checkString "field #6 fixed64"
                 (bytes [0x31, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01],
                  encode [(6, Fixed64 0wx0102030405060708)])
      val () = check "decode field #6 fixed64"
                 (decode (bytes [0x31, 0x08, 0x07, 0x06, 0x05, 0x04, 0x03, 0x02, 0x01])
                    = [(6, Fixed64 0wx0102030405060708)])

      val () = section "multi-byte field tags"
      (* field #16, varint 1 -> tag 0x80 0x01, value 0x01 *)
      val () = checkString "field #16 varint 1"
                 (bytes [0x80, 0x01, 0x01], encode [(16, Varint 1)])
      val () = check "decode field #16 varint 1"
                 (decode (bytes [0x80, 0x01, 0x01]) = [(16, Varint 1)])

      val () = section "messages roundtrip"
      val msg = [ (1, Varint 150)
                , (2, LenDelim "testing")
                , (3, Varint (zigzagEncode ~1))
                , (5, Fixed32 0wxCAFEBABE)
                , (6, Fixed64 0wxDEADBEEFCAFEBABE)
                , (16, Varint 0) ]
      val () = check "encode then decode is identity"
                 (decode (encode msg) = msg)
      (* A known protoc-style serialization of {1: 150, 2: "testing"}. *)
      val knownBytes = bytes [0x08, 0x96, 0x01, 0x12, 0x07] ^ "testing"
      val () = check "decode known protoc bytes"
                 (decode knownBytes = [(1, Varint 150), (2, LenDelim "testing")])
      val () = checkString "re-encode known protoc bytes"
                 (knownBytes, encode (decode knownBytes))
      val () = check "decode empty message" (decode "" = [])

      (* An unexpected exception counts as a failed check, not an aborted run. *)
      fun holds name f = check name (f () handle _ => false)
      fun raisesDomain name f =
        check name ((ignore (f ()); false) handle Domain => true | _ => false)
      val ff9 = List.tabulate (9, fn _ => 0xFF)
      val maxVarint = bytes (ff9 @ [0x01])                 (* 2^64 - 1 *)

      val () = section "varint 64-bit limits"
      val () = check "2^64-1 in 10 bytes"
                 (decodeVarint maxVarint = SOME (18446744073709551615, 10))
      val () = check "10th byte 0x02 -> NONE" (decodeVarint (bytes (ff9 @ [0x02])) = NONE)
      val () = check "10th byte continues -> NONE"
                 (decodeVarint (bytes (ff9 @ [0x81, 0x00])) = NONE)
      val () = check "non-minimal 10-byte zero accepted"
                 (decodeVarint (bytes (List.tabulate (9, fn _ => 0x80) @ [0x00])) = SOME (0, 10))
      val () = check "decode field at 2^64-1"
                 (decode (bytes [0x08] ^ maxVarint) = [(1, Varint 18446744073709551615)])
      val () = checkRaises "decode rejects an 11-byte varint"
                 (fn () => decode (bytes ([0x08, 0xFF] @ ff9 @ [0x01])))
      val () = checkRaises "decode rejects an 11-byte length"
                 (fn () => decode (bytes ([0x0A] @ List.tabulate (10, fn _ => 0x80) @ [0x00])))
      val () = checkString "encode 2^64-1" (maxVarint, encodeVarint 18446744073709551615)
      val () = checkString "encode -1" (maxVarint, encodeVarint ~1)
      val () = checkString "encode -2^63"
                 (bytes (List.tabulate (9, fn _ => 0x80) @ [0x01]),
                  encodeVarint ~9223372036854775808)
      val () = raisesDomain "encode 2^64 raises Domain"
                 (fn () => encodeVarint 18446744073709551616)
      val () = raisesDomain "encode -2^63-1 raises Domain"
                 (fn () => encodeVarint ~9223372036854775809)
      val () = raisesDomain "encode field at 2^64 raises Domain"
                 (fn () => encode [(1, Varint 18446744073709551616)])
      val () = raisesDomain "encode field at -2^64 raises Domain"
                 (fn () => encode [(1, Varint ~18446744073709551616)])

      val () = section "field number range"
      val big = bytes [0x80, 0x80, 0x80, 0x80, 0x08, 0x00]
      val top = bytes [0xF8, 0xFF, 0xFF, 0xFF, 0x0F, 0x00]
      val () = holds "encode field 2^28" (fn () => encode [(268435456, Varint 0)] = big)
      val () = holds "decode field 2^28" (fn () => decode big = [(268435456, Varint 0)])
      val () = holds "encode field 2^29-1" (fn () => encode [(536870911, Varint 0)] = top)
      val () = holds "decode field 2^29-1" (fn () => decode top = [(536870911, Varint 0)])
      val () = raisesDomain "encode field 2^29" (fn () => encode [(536870912, Varint 0)])
      val () = raisesDomain "encode field 0" (fn () => encode [(0, Varint 0)])
      val () = raisesDomain "encode field -1" (fn () => encode [(~1, Varint 0)])
      val () = checkRaises "decode field 2^29"
                 (fn () => decode (bytes [0x80, 0x80, 0x80, 0x80, 0x10, 0x00]))
      val () = checkRaises "decode field 0 (zero padding)" (fn () => decode (bytes [0x00, 0x00]))
      val () = checkRaises "decode zero padding after a valid field"
                 (fn () => decode (bytes [0x08, 0x01, 0x00, 0x00]))

      val () = section "oversized lengths"
      fun malformed name l =
        check name ((ignore (decode (bytes l)); false)
                    handle e => General.exnName e = "Malformed")
      val () = malformed "length one past the end" [0x0A, 0x02, 0x41]
      val () = malformed "length 2^31-1" [0x0A, 0xFF, 0xFF, 0xFF, 0xFF, 0x07]
      val () = malformed "length 2^32-1" [0x0A, 0xFF, 0xFF, 0xFF, 0xFF, 0x0F]
      val () = malformed "length 2^62-1"
                 [0x0A, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x3F]
      val () = malformed "length 2^64-1"
                 [0x0A, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0xFF, 0x01]
      val () = holds "length up to the end"
                 (fn () => decode (bytes [0x0A, 0x02, 0x41, 0x42]) = [(1, LenDelim "AB")])

      val () = section "long messages"
      val many = List.tabulate (20000, fn i => (1 + i mod 20, Varint (LargeInt.fromInt i)))
      val () = check "20000 fields roundtrip" (decode (encode many) = many)
    in
      ()
    end
end
