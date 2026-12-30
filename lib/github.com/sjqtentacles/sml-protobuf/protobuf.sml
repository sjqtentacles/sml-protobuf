(* protobuf.sml

   Protocol Buffers wire-format encoder/decoder. See protobuf.sig for the
   public contract and the references to the spec. *)

structure Protobuf :> PROTOBUF =
struct
  datatype wire =
      Varint   of LargeInt.int
    | Fixed64  of Word64.word
    | LenDelim of string
    | Fixed32  of Word32.word

  (* Varint/zigzag codecs are provided by the vendored sml-varint (see
     sources.mlb). Varint.encodeVarint is byte-identical to the LEB128 form
     protobuf needs for wire type 0, and Varint.zigzag* is the same sint
     mapping. sml-varint works on integers of any size, so the 64-bit limits
     of the protobuf wire format are enforced here. *)
  val minInt64  : LargeInt.int = ~9223372036854775808
  val maxUInt64 : LargeInt.int = 18446744073709551615

  fun encodeVarint n =
    if n < minInt64 orelse n > maxUInt64 then raise Domain
    else Varint.encodeVarint n

  (* Read the varint that starts at index `i` of `s`, in place: SOME (value,
     index after it), or NONE if it is truncated or does not fit in 64 bits
     (more than 10 bytes, or a 10th byte above 1). *)
  fun readVarint (s, i) =
    let
      val n = String.size s
      fun loop (j, mult : LargeInt.int, acc : LargeInt.int) =
        if j >= n then NONE
        else
          let
            val b    = Char.ord (String.sub (s, j))
            val acc' = acc + LargeInt.fromInt (b mod 128) * mult
          in
            if j - i = 9 andalso b > 1 then NONE
            else if b < 128 then SOME (acc', j + 1)
            else loop (j + 1, mult * 128, acc')
          end
    in
      loop (i, 1, 0)
    end

  (* Starting at index 0, the index after the varint is the bytes consumed. *)
  fun decodeVarint s = readVarint (s, 0)

  val zigzagEncode = Varint.zigzagEncode
  val zigzagDecode = Varint.zigzagDecode

  (* --- little-endian fixed-width helpers --- *)

  fun word32ToLE w =
    String.implode
      (List.tabulate (4, fn i =>
        Char.chr (Word32.toInt
          (Word32.andb (Word32.>> (w, Word.fromInt (8 * i)), 0wxFF)))))

  fun word64ToLE w =
    String.implode
      (List.tabulate (8, fn i =>
        Char.chr (Word64.toInt
          (Word64.andb (Word64.>> (w, Word.fromInt (8 * i)), 0wxFF)))))

  fun le32 (s, i) =
    let
      fun byte k = Word32.fromInt (Char.ord (String.sub (s, i + k)))
    in
      Word32.orb (byte 0,
        Word32.orb (Word32.<< (byte 1, 0w8),
          Word32.orb (Word32.<< (byte 2, 0w16),
                      Word32.<< (byte 3, 0w24))))
    end

  fun le64 (s, i) =
    let
      fun byte k = Word64.fromInt (Char.ord (String.sub (s, i + k)))
      fun acc k =
        if k = 8 then 0w0 : Word64.word
        else Word64.orb (Word64.<< (byte k, Word.fromInt (8 * k)), acc (k + 1))
    in
      acc 0
    end

  (* Field numbers are 1 .. 2^29-1, so a tag (number * 8 + wire type) can need
     32 bits: tags are built and split in LargeInt, not default int. *)
  val maxFieldNumber = 536870911

  (* --- encoding --- *)

  fun wireType (Varint _)   = 0
    | wireType (Fixed64 _)  = 1
    | wireType (LenDelim _) = 2
    | wireType (Fixed32 _)  = 5

  fun encodeField (fnum, v) =
    let
      val () = if fnum < 1 orelse fnum > maxFieldNumber then raise Domain else ()
      val tag = encodeVarint (LargeInt.fromInt fnum * 8 + LargeInt.fromInt (wireType v))
      val body =
        case v of
            Varint n   => encodeVarint n
          | Fixed64 w  => word64ToLE w
          | Fixed32 w  => word32ToLE w
          | LenDelim s => encodeVarint (LargeInt.fromInt (String.size s)) ^ s
    in
      tag ^ body
    end

  fun encode fields = String.concat (List.map encodeField fields)

  (* --- decoding --- *)

  exception Malformed of string

  fun decode s =
    let
      val n = String.size s
      fun readVarintAt i =
        case readVarint (s, i) of
            SOME r => r
          | NONE => raise Malformed "truncated or oversized varint"
      fun need (i, k) =
        if i + k > n then raise Malformed "truncated field" else ()
      fun loop i acc =
        if i >= n then List.rev acc
        else
          let
            val (tag, i1) = readVarintAt i
            val num = tag div 8
            val () = if num < 1 orelse num > LargeInt.fromInt maxFieldNumber
                     then raise Malformed "field number out of range" else ()
            val fnum = LargeInt.toInt num
            val wt   = LargeInt.toInt (tag mod 8)
          in
            case wt of
                0 =>
                  let val (v, i2) = readVarintAt i1
                  in loop i2 ((fnum, Varint v) :: acc) end
              | 1 =>
                  ( need (i1, 8)
                  ; loop (i1 + 8) ((fnum, Fixed64 (le64 (s, i1))) :: acc) )
              | 2 =>
                  let
                    val (len, i2) = readVarintAt i1
                    (* compared in LargeInt: a length can need 64 bits *)
                    val () = if len > LargeInt.fromInt (n - i2)
                             then raise Malformed "truncated field" else ()
                    val len = LargeInt.toInt len
                    val data = String.substring (s, i2, len)
                  in
                    loop (i2 + len) ((fnum, LenDelim data) :: acc)
                  end
              | 5 =>
                  ( need (i1, 4)
                  ; loop (i1 + 4) ((fnum, Fixed32 (le32 (s, i1))) :: acc) )
              | _ => raise Malformed ("unknown wire type " ^ Int.toString wt)
          end
    in
      loop 0 []
    end
end
