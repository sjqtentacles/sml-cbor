(* demo.sml - encodes and decodes a handful of CBOR (RFC 8949) values,
   contrasts arbitrary-order `encode` with key-sorted `encodeCanonical`, and
   round-trips an array through decode. Deterministic: no wall-clock, no
   unseeded randomness, no formatted reals. *)

structure C = Cbor

fun toHex s =
  String.concat
    (List.map
       (fn c =>
          let val h = "0123456789abcdef"
              val n = Char.ord c
          in String.str (String.sub (h, n div 16)) ^
             String.str (String.sub (h, n mod 16))
          end)
       (String.explode s))

fun tToString (C.Uint n)      = "Uint " ^ IntInf.toString n
  | tToString (C.Nint n)      = "Nint " ^ IntInf.toString n
  | tToString (C.Text s)      = "Text \"" ^ s ^ "\""
  | tToString (C.Array elems) = "Array[" ^ Int.toString (List.length elems) ^ "]"
  | tToString (C.Map pairs)   = "Map[" ^ Int.toString (List.length pairs) ^ "]"
  | tToString (C.Tag (n, _))  = "Tag " ^ IntInf.toString n
  | tToString _                = "<other>"

fun equalT (C.Uint a, C.Uint b) = a = b
  | equalT (C.Nint a, C.Nint b) = a = b
  | equalT (C.Bytes a, C.Bytes b) = a = b
  | equalT (C.Text a, C.Text b) = a = b
  | equalT (C.Array a, C.Array b) =
      List.length a = List.length b andalso
      List.all (fn p => equalT p) (ListPair.zip (a, b))
  | equalT (C.Map a, C.Map b) =
      List.length a = List.length b andalso
      List.all (fn ((k1, v1), (k2, v2)) => equalT (k1, k2) andalso equalT (v1, v2))
               (ListPair.zip (a, b))
  | equalT (C.Tag (n1, c1), C.Tag (n2, c2)) = n1 = n2 andalso equalT (c1, c2)
  | equalT (C.Simple a, C.Simple b) = a = b
  | equalT (C.Float a, C.Float b) = Real.== (a, b)
  | equalT (_, _) = false

val () = print "-- Uint / Nint --\n"
val uintBytes = C.encode (C.Uint 42)
val nintBytes = C.encode (C.Nint 9)   (* Nint 9 = -1 - 9 = -10 *)
val () = print ("  encode (Uint 42) = " ^ toHex uintBytes ^ "\n")
val () = print ("  encode (Nint 9)  = " ^ toHex nintBytes ^ "  (CBOR value -10)\n")
val () = print ("  decode back      = " ^ tToString (C.decode uintBytes)
                ^ ", " ^ tToString (C.decode nintBytes) ^ "\n")

val () = print "\n-- Map: encode (insertion order) vs encodeCanonical (RFC 8949 sorted) --\n"
val m = C.Map [ (C.Text "z", C.Uint 1)
              , (C.Uint 10,  C.Uint 2)
              , (C.Text "a", C.Uint 3)
              ]
val () = print ("  encode          = " ^ toHex (C.encode m) ^ "\n")
val () = print ("  encodeCanonical = " ^ toHex (C.encodeCanonical m) ^ "\n")

val () = print "\n-- Array round-trip --\n"
val arr = C.Array [C.Uint 1, C.Uint 2, C.Uint 3]
val arrBytes = C.encode arr
val arrBack  = C.decode arrBytes
val () = print ("  encode (Array [1,2,3]) = " ^ toHex arrBytes ^ "\n")
val () = print ("  decode round-trips      = " ^ Bool.toString (equalT (arr, arrBack)) ^ "\n")

val () = print "\n-- Tagged datetime (tag 0 = RFC 3339 text date/time) --\n"
val tagged = C.Tag (0, C.Text "2013-03-21T20:04:00Z")
val () = print ("  encode (Tag (0, ...)) = " ^ toHex (C.encode tagged) ^ "\n")
