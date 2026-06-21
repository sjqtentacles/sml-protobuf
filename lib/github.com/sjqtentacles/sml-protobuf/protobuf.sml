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

  (* 2^64, used to map negative varints to their unsigned two's-complement
     representation, matching protoc's treatment of negative int32/int64. *)
  val twoPow64 : LargeInt.int = 18446744073709551616

  fun encodeVarint n =
    let
      val n = if n < 0 then n + twoPow64 else n
      fun loop n acc =
        let
          val low  = LargeInt.toInt (n mod 128)
          val rest = n div 128
        in
          if rest = 0 then List.rev (Char.chr low :: acc)
          else loop rest (Char.chr (low + 128) :: acc)
        end
    in
      String.implode (loop n [])
    end

  fun decodeVarint s =
    let
      val n = String.size s
      fun loop i mult acc =
        if i >= n then NONE
        else
          let
            val b    = Char.ord (String.sub (s, i))
            val acc' = acc + LargeInt.fromInt (b mod 128) * mult
          in
            if b < 128 then SOME (acc', i + 1)
            else loop (i + 1) (mult * 128) acc'
          end
    in
      if n = 0 then NONE else loop 0 1 0
    end

  fun zigzagEncode (n : LargeInt.int) : LargeInt.int =
    if n >= 0 then n * 2 else (~n) * 2 - 1
  fun zigzagDecode (u : LargeInt.int) : LargeInt.int =
    if u mod 2 = 0 then u div 2 else ~((u + 1) div 2)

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
