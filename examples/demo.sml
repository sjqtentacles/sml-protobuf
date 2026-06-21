(* demo.sml

   Encode a small protobuf message, print its bytes as hex, then decode it
   back and show the recovered fields. Pure and deterministic. *)

fun toHex s =
  String.concatWith " "
    (List.map
      (fn c =>
        let val h = Int.fmt StringCvt.HEX (Char.ord c)
        in if String.size h = 1 then "0" ^ h else h end)
      (String.explode s))

fun wireToString w =
  case w of
      Protobuf.Varint n   => "Varint "   ^ LargeInt.toString n
    | Protobuf.Fixed64 x  => "Fixed64 0x" ^ Word64.toString x
    | Protobuf.Fixed32 x  => "Fixed32 0x" ^ Word32.toString x
    | Protobuf.LenDelim s => "LenDelim \"" ^ s ^ "\""

fun showField (fnum, w) =
  print ("  #" ^ Int.toString fnum ^ " = " ^ wireToString w ^ "\n")

val () =
  let
    (* { 1: 150, 2: "testing", 3: sint(-2), 5: fixed32 0xCAFEBABE } *)
    val message =
      [ (1, Protobuf.Varint 150)
      , (2, Protobuf.LenDelim "testing")
      , (3, Protobuf.Varint (Protobuf.zigzagEncode ~2))
      , (5, Protobuf.Fixed32 0wxCAFEBABE) ]

    val encoded = Protobuf.encode message
  in
    print "encoded message:\n";
    print ("  hex   : " ^ toHex encoded ^ "\n");
    print ("  bytes : " ^ Int.toString (String.size encoded) ^ "\n\n");
    print "decoded fields:\n";
    List.app showField (Protobuf.decode encoded);
    print ("\nfield #3 as signed (zigzag): "
           ^ LargeInt.toString
               (case List.find (fn (n, _) => n = 3) (Protobuf.decode encoded) of
                    SOME (_, Protobuf.Varint v) => Protobuf.zigzagDecode v
                  | _ => 0)
           ^ "\n");
    print ("roundtrip ok: "
           ^ Bool.toString (Protobuf.encode (Protobuf.decode encoded) = encoded)
           ^ "\n")
  end
