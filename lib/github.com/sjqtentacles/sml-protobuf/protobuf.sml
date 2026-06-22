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
     sources.mlb). Varint.encodeVarint/decodeVarint are byte-identical to the
     LEB128 forms protobuf needs for wire type 0, and Varint.zigzag* is the same
     sint mapping; we re-export them here so the public PROTOBUF surface and the
     internal encoder/decoder share a single implementation. *)
  val encodeVarint = Varint.encodeVarint
  val decodeVarint = Varint.decodeVarint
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

  (* --- encoding --- *)

  fun wireType (Varint _)   = 0
    | wireType (Fixed64 _)  = 1
    | wireType (LenDelim _) = 2
    | wireType (Fixed32 _)  = 5

  fun encodeField (fnum, v) =
    let
      val tag = encodeVarint (LargeInt.fromInt (fnum * 8 + wireType v))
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
        case decodeVarint (String.substring (s, i, n - i)) of
            SOME (v, used) => (v, i + used)
          | NONE => raise Malformed "truncated varint"
      fun need (i, k) =
        if i + k > n then raise Malformed "truncated field" else ()
      fun loop i acc =
        if i >= n then List.rev acc
        else
          let
            val (tag, i1) = readVarintAt i
            val tagI = LargeInt.toInt tag
            val fnum = tagI div 8
            val wt   = tagI mod 8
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
                    val len = LargeInt.toInt len
                    val () = need (i2, len)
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
