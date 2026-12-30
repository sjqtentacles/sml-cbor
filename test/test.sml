(* test.sml — CBOR test suite covering RFC 8949 Appendix A vectors *)
structure Tests =
struct

  (* Helper: convert a string to a hex dump for error messages *)
  fun hexDump (s : string) : string =
    String.concat
      (List.map
        (fn c =>
          let val n = Char.ord c
              val hi = n div 16
              val lo = n mod 16
              fun hex d = if d < 10 then Char.chr (d + 48)
                          else Char.chr (d + 87)
          in String.implode [hex hi, hex lo, #" "] end)
        (String.explode s))

  fun checkEncode (name : string) (item : Cbor.t) (expected : string) =
    let val actual = Cbor.encode item
    in
      if actual = expected then
        Harness.check name true
      else
        ( print ("  FAIL - " ^ name ^ ": expected " ^ hexDump expected ^
                 " got " ^ hexDump actual ^ "\n")
        ; Harness.check name false )
    end

  fun checkDecode (name : string) (encoded : string) (expected : Cbor.t) =
    let val actual = Cbor.decode encoded
    in
      if Cbor.encode actual = Cbor.encode expected then
        Harness.check name true
      else
        Harness.check name false
    end

  (* Build a one-byte string from an int 0-255 *)
  fun b (n : int) : string = String.str (Char.chr n)
  fun bs (ns : int list) : string = String.concat (List.map b ns)

  (* Render a byte string as uppercase hex (no separators) for assertions *)
  fun toHex (s : string) : string =
    String.concat
      (List.map
        (fn c =>
          let val n = Char.ord c
              fun hx d = if d < 10 then Char.chr (d + 48) else Char.chr (d + 55)
          in String.implode [hx (n div 16), hx (n mod 16)] end)
        (String.explode s))

  fun run () =
    let
      val () = Harness.reset ()

      (* ---------------------------------------------------------------- *)
      (* Section 1: Unsigned integers (major type 0)                      *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Uint encoding"

      (* 1. Uint 0 -> 0x00 *)
      val () = checkEncode "Uint 0" (Cbor.Uint (IntInf.fromInt 0)) (b 0x00)

      (* 2. Uint 1 -> 0x01 *)
      val () = checkEncode "Uint 1" (Cbor.Uint (IntInf.fromInt 1)) (b 0x01)

      (* 3. Uint 10 -> 0x0a *)
      val () = checkEncode "Uint 10" (Cbor.Uint (IntInf.fromInt 10)) (b 0x0a)

      (* 4. Uint 23 -> 0x17 *)
      val () = checkEncode "Uint 23" (Cbor.Uint (IntInf.fromInt 23)) (b 0x17)

      (* 5. Uint 24 -> 0x18 0x18 *)
      val () = checkEncode "Uint 24" (Cbor.Uint (IntInf.fromInt 24)) (bs [0x18, 0x18])

      (* 6. Uint 25 -> 0x18 0x19 *)
      val () = checkEncode "Uint 25" (Cbor.Uint (IntInf.fromInt 25)) (bs [0x18, 0x19])

      (* 7. Uint 100 -> 0x18 0x64 *)
      val () = checkEncode "Uint 100" (Cbor.Uint (IntInf.fromInt 100)) (bs [0x18, 0x64])

      (* 8. Uint 1000 -> 0x19 0x03 0xe8 *)
      val () = checkEncode "Uint 1000" (Cbor.Uint (IntInf.fromInt 1000)) (bs [0x19, 0x03, 0xe8])

      (* ---------------------------------------------------------------- *)
      (* Section 2: Negative integers (major type 1)                      *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Nint encoding"

      (* 9. Nint 0 (i.e. -1) -> 0x20 *)
      val () = checkEncode "Nint(-1) encoded as Nint 0" (Cbor.Nint (IntInf.fromInt 0)) (b 0x20)

      (* 10. Nint 9 (i.e. -10) -> 0x29 *)
      val () = checkEncode "Nint(-10) encoded as Nint 9" (Cbor.Nint (IntInf.fromInt 9)) (b 0x29)

      (* ---------------------------------------------------------------- *)
      (* Section 3: Byte strings (major type 2)                           *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Bytes encoding"

      (* 11. Bytes "" -> 0x40 *)
      val () = checkEncode "Bytes empty" (Cbor.Bytes "") (b 0x40)

      (* 12. Bytes "\x01\x02\x03\x04" -> 0x44 0x01 0x02 0x03 0x04 *)
      val () = checkEncode "Bytes 4 bytes"
                 (Cbor.Bytes (bs [0x01, 0x02, 0x03, 0x04]))
                 (bs [0x44, 0x01, 0x02, 0x03, 0x04])

      (* ---------------------------------------------------------------- *)
      (* Section 4: Text strings (major type 3)                           *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Text encoding"

      (* 13. Text "" -> 0x60 *)
      val () = checkEncode "Text empty" (Cbor.Text "") (b 0x60)

      (* 14. Text "a" -> 0x61 0x61 *)
      val () = checkEncode "Text \"a\"" (Cbor.Text "a") (bs [0x61, 0x61])

      (* 15. Text "IETF" -> 0x64 0x49 0x45 0x54 0x46 *)
      val () = checkEncode "Text \"IETF\""
                 (Cbor.Text "IETF")
                 (bs [0x64, 0x49, 0x45, 0x54, 0x46])

      (* ---------------------------------------------------------------- *)
      (* Section 5: Arrays (major type 4)                                 *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Array encoding"

      (* 16. Array [] -> 0x80 *)
      val () = checkEncode "Array empty" (Cbor.Array []) (b 0x80)

      (* 17. Array [1,2,3] -> 0x83 0x01 0x02 0x03 *)
      val () = checkEncode "Array [1,2,3]"
                 (Cbor.Array [ Cbor.Uint (IntInf.fromInt 1)
                              , Cbor.Uint (IntInf.fromInt 2)
                              , Cbor.Uint (IntInf.fromInt 3) ])
                 (bs [0x83, 0x01, 0x02, 0x03])

      (* ---------------------------------------------------------------- *)
      (* Section 6: Maps (major type 5)                                   *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Map encoding"

      (* 18. Map [] -> 0xa0 *)
      val () = checkEncode "Map empty" (Cbor.Map []) (b 0xa0)

      (* ---------------------------------------------------------------- *)
      (* Section 7: Simple values (major type 7)                          *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Simple values"

      (* 19. false -> 0xf4 *)
      val () = checkEncode "Simple false" (Cbor.Simple 20) (b 0xf4)

      (* 20. true -> 0xf5 *)
      val () = checkEncode "Simple true" (Cbor.Simple 21) (b 0xf5)

      (* 21. null -> 0xf6 *)
      val () = checkEncode "Simple null" (Cbor.Simple 22) (b 0xf6)

      (* ---------------------------------------------------------------- *)
      (* Section 8: Decode tests                                          *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Decode"

      (* 22. decode(encode(x)) roundtrip for Uint 0 *)
      val () = checkDecode "Decode Uint 0"  (b 0x00) (Cbor.Uint (IntInf.fromInt 0))
      val () = checkDecode "Decode Uint 1"  (b 0x01) (Cbor.Uint (IntInf.fromInt 1))
      val () = checkDecode "Decode Uint 10" (b 0x0a) (Cbor.Uint (IntInf.fromInt 10))
      val () = checkDecode "Decode Uint 23" (b 0x17) (Cbor.Uint (IntInf.fromInt 23))
      val () = checkDecode "Decode Uint 24" (bs [0x18, 0x18]) (Cbor.Uint (IntInf.fromInt 24))
      val () = checkDecode "Decode Uint 1000" (bs [0x19, 0x03, 0xe8]) (Cbor.Uint (IntInf.fromInt 1000))
      val () = checkDecode "Decode Nint(-1)" (b 0x20) (Cbor.Nint (IntInf.fromInt 0))
      val () = checkDecode "Decode Bytes empty" (b 0x40) (Cbor.Bytes "")
      val () = checkDecode "Decode Text empty" (b 0x60) (Cbor.Text "")
      val () = checkDecode "Decode Text IETF"
                 (bs [0x64, 0x49, 0x45, 0x54, 0x46])
                 (Cbor.Text "IETF")
      val () = checkDecode "Decode Array empty" (b 0x80) (Cbor.Array [])
      val () = checkDecode "Decode Map empty" (b 0xa0) (Cbor.Map [])
      val () = checkDecode "Decode Simple false" (b 0xf4) (Cbor.Simple 20)
      val () = checkDecode "Decode Simple true"  (b 0xf5) (Cbor.Simple 21)
      val () = checkDecode "Decode Simple null"  (b 0xf6) (Cbor.Simple 22)

      (* ---------------------------------------------------------------- *)
      (* Section 9: Roundtrip encode/decode                               *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Roundtrip"

      fun roundtrip name item =
        let val enc = Cbor.encode item
            val dec = Cbor.decode enc
        in
          Harness.check name (Cbor.encode dec = enc)
        end

      val () = roundtrip "RT Uint 0"    (Cbor.Uint (IntInf.fromInt 0))
      val () = roundtrip "RT Uint 100"  (Cbor.Uint (IntInf.fromInt 100))
      val () = roundtrip "RT Uint 1000" (Cbor.Uint (IntInf.fromInt 1000))
      val () = roundtrip "RT Nint 0"    (Cbor.Nint (IntInf.fromInt 0))
      val () = roundtrip "RT Nint 9"    (Cbor.Nint (IntInf.fromInt 9))
      val () = roundtrip "RT Bytes"     (Cbor.Bytes (bs [0x01, 0x02, 0x03, 0x04]))
      val () = roundtrip "RT Text IETF" (Cbor.Text "IETF")
      val () = roundtrip "RT Array 123"
                 (Cbor.Array [ Cbor.Uint (IntInf.fromInt 1)
                              , Cbor.Uint (IntInf.fromInt 2)
                              , Cbor.Uint (IntInf.fromInt 3) ])
      val () = roundtrip "RT Map"
                 (Cbor.Map [ (Cbor.Text "a", Cbor.Uint (IntInf.fromInt 1))
                            , (Cbor.Text "b", Cbor.Uint (IntInf.fromInt 2)) ])
      val () = roundtrip "RT Simple false" (Cbor.Simple 20)
      val () = roundtrip "RT Simple true"  (Cbor.Simple 21)
      val () = roundtrip "RT Simple null"  (Cbor.Simple 22)
      val () = roundtrip "RT Tag"
                 (Cbor.Tag (IntInf.fromInt 1, Cbor.Uint (IntInf.fromInt 1363896240)))

      (* ---------------------------------------------------------------- *)
      (* Section 10: Large integer encoding                               *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Large integers"

      val () = checkEncode "Uint 65535" (Cbor.Uint (IntInf.fromInt 65535))
                 (bs [0x19, 0xff, 0xff])
      val () = checkEncode "Uint 65536" (Cbor.Uint (IntInf.fromInt 65536))
                 (bs [0x1a, 0x00, 0x01, 0x00, 0x00])
      val () = checkEncode "Uint 4294967295"
                 (Cbor.Uint (IntInf.* (IntInf.fromInt 65536, IntInf.fromInt 65536) - IntInf.fromInt 1))
                 (bs [0x1a, 0xff, 0xff, 0xff, 0xff])

      (* ---------------------------------------------------------------- *)
      (* Section 11: Canonical encoding (RFC 8949 Section 4.2.1)          *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Canonical encoding"

      val u  = Cbor.Uint o IntInf.fromInt

      (* Map {1:2, 3:4} -> A2 01 02 03 04 (already sorted) *)
      val () = Harness.checkString "Canonical map {1:2,3:4}"
                 ( "A201020304"
                 , toHex (Cbor.encodeCanonical
                     (Cbor.Map [ (u 1, u 2), (u 3, u 4) ])) )

      (* RFC 7049 Section 3.9 canonical key ordering. Keys 10, 100, -1,
         "z", "aa" have canonical key encodings 0x0a, 0x18 0x64, 0x20,
         0x61 0x7a, 0x62 0x61 0x61 and must sort in that order regardless
         of insertion order. Built here in a SCRAMBLED order. *)
      val scrambled =
        Cbor.Map
          [ (Cbor.Text "aa",        u 5)
          , (u 100,                 u 2)
          , (Cbor.Text "z",         u 4)
          , (u 10,                  u 1)
          , (Cbor.Nint (IntInf.fromInt 0), u 3) ]
      (* sorted: A5 0A 01 18 64 02 20 03 61 7A 04 62 61 61 05 *)
      val () = Harness.checkString "Canonical RFC 7049 3.9 key ordering"
                 ( "A50A011864022003617A0462616105"
                 , toHex (Cbor.encodeCanonical scrambled) )

      (* Sorted output must also pass through encodeCanonical unchanged
         (idempotence over already-canonical input). *)
      val () = Harness.checkString "Canonical idempotent on sorted map"
                 ( toHex (Cbor.encodeCanonical scrambled)
                 , toHex (Cbor.encodeCanonical (Cbor.decode (Cbor.encodeCanonical scrambled))) )

      (* Superset: with no maps present, encodeCanonical = encode. *)
      fun agree name item =
        Harness.check name (Cbor.encodeCanonical item = Cbor.encode item)

      val () = agree "Canonical = encode: Uint 1000" (u 1000)
      val () = agree "Canonical = encode: Nint 9"    (Cbor.Nint (IntInf.fromInt 9))
      val () = agree "Canonical = encode: Text"      (Cbor.Text "IETF")
      val () = agree "Canonical = encode: Bytes"     (Cbor.Bytes (bs [0x01, 0x02, 0x03]))
      val () = agree "Canonical = encode: Array"
                 (Cbor.Array [u 1, u 2, u 3])
      val () = agree "Canonical = encode: Simple"    (Cbor.Simple 22)

      (* Round-trip through decode (compare via the canonical encoding so
         map key ordering is well-defined). *)
      fun rtCanon name item =
        Harness.check name
          (Cbor.encodeCanonical (Cbor.decode (Cbor.encodeCanonical item))
             = Cbor.encodeCanonical item)

      val () = rtCanon "RT canonical: Uint 1000" (u 1000)
      val () = rtCanon "RT canonical: Array"     (Cbor.Array [u 1, u 2, u 3])
      val () = rtCanon "RT canonical: scrambled map" scrambled
      val () = rtCanon "RT canonical: nested map"
                 (Cbor.Map
                   [ (Cbor.Text "b", Cbor.Array [u 1, u 2])
                   , (Cbor.Text "a",
                      Cbor.Map [ (u 2, Cbor.Text "y")
                               , (u 1, Cbor.Text "x") ]) ])

      (* For an already-sorted structure, decode reconstructs it exactly,
         so the plain encode of the decoded value matches the original. *)
      val sortedNested =
        Cbor.Map
          [ (u 1, Cbor.Array [u 7, u 8])
          , (u 2, Cbor.Map [ (Cbor.Text "a", u 1) ]) ]
      val () = Harness.check "RT canonical decode equals original (sorted)"
                 (Cbor.encode (Cbor.decode (Cbor.encodeCanonical sortedNested))
                    = Cbor.encode sortedNested)

      (* Nested maps inside arrays are canonicalized too: the inner map's
         keys are reordered even when it is wrapped in an array.
         Array [ Map {3:4, 1:2} ] -> 81 A2 01 02 03 04 *)
      val () = Harness.checkString "Canonical nested map in array"
                 ( "81A201020304"
                 , toHex (Cbor.encodeCanonical
                     (Cbor.Array [ Cbor.Map [ (u 3, u 4), (u 1, u 2) ] ])) )

      (* ---------------------------------------------------------------- *)
      (* Section 11b: Floats, shortest form                               *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Floats"

      fun p2 k = Math.pow (2.0, Real.fromInt k)
      fun checkFloat (name, r, hex) =
        ( Harness.checkString ("Float " ^ name) (hex, toHex (Cbor.encode (Cbor.Float r)))
        ; Harness.checkString ("Float " ^ name ^ " canonical")
            (hex, toHex (Cbor.encodeCanonical (Cbor.Float r)))
        ; Harness.check ("Float " ^ name ^ " decodes back")
            (case Cbor.decode (Cbor.encode (Cbor.Float r)) of
               Cbor.Float r' =>
                 (Real.isNan r andalso Real.isNan r') orelse
                 (Real.== (r, r') andalso Real.signBit r = Real.signBit r')
             | _ => false) )

      (* RFC 8949 Appendix A *)
      val () = List.app checkFloat
        [ ("0.0", 0.0, "F90000")
        , ("-0.0", ~0.0, "F98000")
        , ("1.0", 1.0, "F93C00")
        , ("1.1", 1.1, "FB3FF199999999999A")
        , ("1.5", 1.5, "F93E00")
        , ("65504.0", 65504.0, "F97BFF")
        , ("100000.0", 100000.0, "FA47C35000")
        , ("3.4028234663852886e38", p2 128 - p2 104, "FA7F7FFFFF")
        , ("1.0e300", 1.0e300, "FB7E37E43C8800759C")
        , ("5.960464477539063e-8", p2 ~24, "F90001")
        , ("0.00006103515625", 0.00006103515625, "F90400")
        , ("-4.0", ~4.0, "F9C400")
        , ("-4.1", ~4.1, "FBC010666666666666")
        , ("Infinity", Real.posInf, "F97C00")
        , ("NaN", 0.0 / 0.0, "F97E00")
        , ("-Infinity", Real.negInf, "F9FC00") ]

      (* Either side of each limit of the three formats *)
      val () = List.app checkFloat
        [ ("65520.0", 65520.0, "FA477FF000")
        , ("1+2^-10", 1.0 + p2 ~10, "F93C01")
        , ("1+2^-11", 1.0 + p2 ~11, "FA3F801000")
        , ("1023*2^-24", 1023.0 * p2 ~24, "F903FF")
        , ("2^-25", p2 ~25, "FA33000000")
        , ("1+2^-23", 1.0 + p2 ~23, "FA3F800001")
        , ("1+2^-24", 1.0 + p2 ~24, "FB3FF0000010000000")
        , ("2^128", p2 128, "FB47F0000000000000")
        , ("2^-126", p2 ~126, "FA00800000")
        , ("2^-126-2^-149", p2 ~126 - p2 ~149, "FA007FFFFF")
        , ("2^-149", p2 ~149, "FA00000001")
        , ("-2^-149", ~ (p2 ~149), "FA80000001")
        , ("2^-150", p2 ~150, "FB3690000000000000")
        , ("smallest subnormal", p2 ~1074, "FB0000000000000001")
        , ("negative subnormal", ~3.0 * p2 ~1074, "FB8000000000000003")
        , ("largest subnormal", p2 ~1022 - p2 ~1074, "FB000FFFFFFFFFFFFF")
        , ("smallest normal", p2 ~1022, "FB0010000000000000") ]

      (* ---------------------------------------------------------------- *)
      (* Section 11c: Values and input that must be rejected              *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Rejected values and input"

      fun rejects name v =
        ( Harness.check ("encode rejects " ^ name)
            ((ignore (Cbor.encode v); false)
             handle Cbor.EncodeError _ => true | _ => false)
        ; Harness.check ("encodeCanonical rejects " ^ name)
            ((ignore (Cbor.encodeCanonical v); false)
             handle Cbor.EncodeError _ => true | _ => false) )
      val two64 = IntInf.pow (IntInf.fromInt 2, 64)
      val minus1 = IntInf.fromInt ~1
      val () = rejects "Uint 2^64" (Cbor.Uint two64)
      val () = rejects "Uint -1" (Cbor.Uint minus1)
      val () = rejects "Nint 2^64" (Cbor.Nint two64)
      val () = rejects "Nint -1" (Cbor.Nint minus1)
      val () = rejects "Tag 2^64" (Cbor.Tag (two64, u 0))
      val () = rejects "Tag -1" (Cbor.Tag (minus1, u 0))
      val () = rejects "a nested bad value" (Cbor.Array [u 1, Cbor.Uint two64])
      val () = checkEncode "Nint 2^64-1" (Cbor.Nint (two64 - IntInf.fromInt 1))
                 (bs [0x3b, 255, 255, 255, 255, 255, 255, 255, 255])
      val () = rejects "Simple -1" (Cbor.Simple ~1)
      val () = rejects "Simple 24" (Cbor.Simple 24)
      val () = rejects "Simple 31" (Cbor.Simple 31)
      val () = rejects "Simple 256" (Cbor.Simple 256)
      val () = checkEncode "Simple 23" (Cbor.Simple 23) (bs [0xf7])
      val () = checkEncode "Simple 32" (Cbor.Simple 32) (bs [0xf8, 0x20])
      val () = checkEncode "Simple 255" (Cbor.Simple 255) (bs [0xf8, 0xff])

      val dup = Cbor.Map [(u 1, u 2), (u 3, u 4), (u 1, u 5)]
      val () = Harness.check "encodeCanonical rejects duplicate keys"
                 ((ignore (Cbor.encodeCanonical (Cbor.Array [dup])); false)
                  handle Cbor.EncodeError _ => true | _ => false)
      val () = checkEncode "encode keeps duplicate keys" dup (bs [0xa3, 1, 2, 3, 4, 1, 5])

      fun malformed name bytes =
        Harness.check ("decode rejects " ^ name)
          ((ignore (Cbor.decode (bs bytes)); false)
           handle Cbor.DecodeError _ => true | _ => false)
      val () = malformed "simple 0 in two bytes" [0xf8, 0x00]
      val () = malformed "simple 20 in two bytes" [0xf8, 0x14]
      val () = malformed "simple 31 in two bytes" [0xf8, 0x1f]
      val () = Harness.check "decode accepts simple 32"
                 (case Cbor.decode (bs [0xf8, 0x20]) of Cbor.Simple 32 => true | _ => false)
      (* Hostile lengths: past 32 bits, past 63 bits, and one that only
         overflows once the read position is added. *)
      val ff8 = [255, 255, 255, 255, 255, 255, 255, 255]
      val () = List.app
        (fn (kind, mt) =>
           ( malformed (kind ^ " of 2^64-1") ((mt + 27) :: ff8)
           ; malformed (kind ^ " of 2^32-1") ((mt + 26) :: List.take (ff8, 4))
           ; malformed (kind ^ " of 2^31-1") [mt + 26, 0x7f, 255, 255, 255] ))
        [("bytes", 0x40), ("text", 0x60), ("array", 0x80), ("map", 0xa0)]
      val () = malformed "bytes one short" [0x43, 1, 2]
      val () = checkDecode "bytes exactly filling the input" (bs [0x42, 1, 2])
                 (Cbor.Bytes (bs [1, 2]))
      val () = malformed "map one item short" [0xa2, 1, 2, 3]
      val () = checkDecode "map exactly filling the input" (bs [0xa2, 1, 2, 3, 4])
                 (Cbor.Map [(u 1, u 2), (u 3, u 4)])

      (* ---------------------------------------------------------------- *)
      (* Section 12: Properties (sml-check)                               *)
      (* ---------------------------------------------------------------- *)
      val () = Harness.section "Properties (sml-check)"

      (* decode(encode v) is the central law for this codec. Cbor.t carries
         a `real` field so it is not an equality type; we compare via
         re-encoding to bytes, exactly as the hand-written `roundtrip`
         helper above does. A small recursive generator (depth capped at 2)
         builds nested arrays/maps over int/bytes/text/simple/float leaves. *)

      val genByteStr : string Check.gen =
        Check.map (String.implode o List.map Char.chr)
          (Check.resize 16 (Check.listOf (Check.choose (0, 255))))

      fun genLeaf () : Cbor.t Check.gen =
        Check.oneof
          [ Check.map (Cbor.Uint o IntInf.fromInt) (Check.choose (0, 1000000))
          , Check.map (Cbor.Nint o IntInf.fromInt) (Check.choose (0, 1000000))
          , Check.map Cbor.Bytes genByteStr
          , Check.map Cbor.Text genByteStr
            (* 24..31 have no well-formed encoding (RFC 8949 Section 3.3) *)
          , Check.map (fn n => Cbor.Simple (if n >= 24 andalso n < 32 then n + 8 else n))
              (Check.choose (0, 255))
          , Check.map Cbor.Float (Check.realRange (~1000.0, 1000.0))
          ]

      fun genValue (depth : int) : Cbor.t Check.gen =
        if depth <= 0 then genLeaf ()
        else
          Check.oneof
            [ genLeaf ()
            , Check.map Cbor.Array (Check.resize 3 (Check.listOf (genValue (depth - 1))))
            , Check.map Cbor.Map
                (Check.resize 3
                   (Check.listOf (Check.tuple2 (genLeaf (), genValue (depth - 1)))))
            ]

      val genCborValue : Cbor.t Check.gen = genValue 2

      fun showValue (v : Cbor.t) : string = hexDump (Cbor.encode v)

      val () =
        Harness.check "prop: decode(encode v) round-trips (small nested values)"
          (case Check.quickCheck
                  (Check.forAll genCborValue showValue
                     (fn v => Cbor.encode (Cbor.decode (Cbor.encode v)) = Cbor.encode v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: decode(encodeCanonical v) re-encodes canonically to the same bytes"
          (case Check.quickCheck
                  (Check.forAll genCborValue showValue
                     (fn v =>
                        Cbor.encodeCanonical (Cbor.decode (Cbor.encodeCanonical v))
                          = Cbor.encodeCanonical v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      val () =
        Harness.check "prop: encode is deterministic"
          (case Check.quickCheck
                  (Check.forAll genCborValue showValue
                     (fn v => Cbor.encode v = Cbor.encode v)) of
               Check.Passed _ => true
             | Check.Failed _ => false)

      (* encodeCanonical only ever reorders map entries; it never changes
         the total byte count. *)
      val () =
        Harness.check "prop: encodeCanonical has the same length as encode"
          (case Check.quickCheck
                  (Check.forAll genCborValue showValue
                     (fn v => String.size (Cbor.encodeCanonical v) = String.size (Cbor.encode v))) of
               Check.Passed _ => true
             | Check.Failed _ => false)

    in
      Harness.run ()
    end

end
