# sml-cbor

[![CI](https://github.com/sjqtentacles/sml-cbor/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-cbor/actions/workflows/ci.yml)

CBOR (Concise Binary Object Representation) encoder/decoder in pure Standard ML (RFC 8949)

## Installation

```
smlpkg add github.com/sjqtentacles/sml-cbor
smlpkg sync
```

## Usage

```sml
open Cbor

(* Build a CBOR value *)
val v = Map [ (Text "name",  Text "Alice")
            , (Text "age",   Uint (IntInf.fromInt 30))
            , (Text "scores", Array [Uint (IntInf.fromInt 95), Uint (IntInf.fromInt 87)])
            ]

(* Encode to bytes *)
val bytes = encode v

(* Decode from bytes *)
val decoded = decode bytes
(* => Map [("name", "Alice"), ("age", 30), ...] *)

(* Primitive types *)
val _ = encode (Uint (IntInf.fromInt 42))
val _ = encode (Nint (IntInf.fromInt 1))   (* negative: -1 - n *)
val _ = encode (Bytes "\xde\xad\xbe\xef")
val _ = encode (Float 3.14)
val _ = encode (Simple 20)                 (* false = Simple 20, true = Simple 21 *)

(* Deterministic (canonical) encoding: sorts map keys, definite lengths *)
val canon = encodeCanonical v
```

## API (`signature CBOR`)

```sml
datatype t
  = Uint   of IntInf.int    (* unsigned integer        *)
  | Nint   of IntInf.int    (* negative integer -1 - n  *)
  | Bytes  of string        (* byte string             *)
  | Text   of string        (* UTF-8 text string       *)
  | Array  of t list
  | Map    of (t * t) list
  | Tag    of IntInf.int * t
  | Simple of int
  | Float  of real

exception EncodeError of string     (* value CBOR cannot represent   *)
exception DecodeError of string     (* malformed or truncated input  *)

val encode          : t -> string   (* shortest-form, definite-length *)
val encodeCanonical : t -> string   (* RFC 8949 Section 4.2.1 deterministic *)
val decode          : string -> t
```

`encode` and `encodeCanonical` write each `Float` in the shortest of half,
single and double precision that holds its exact value (`1.5` is `f9 3e 00`,
any NaN is `f9 7e 00`). They raise `EncodeError` for a `Uint`, `Nint` or `Tag`
argument outside 0 .. 2^64-1 and for a `Simple` outside 0..23 and 32..255.

### RFC 8949 deterministic encoding

`encodeCanonical` produces the Core Deterministic Encoding of RFC 8949
Section 4.2.1: integers, lengths and floats use the shortest (preferred) form, every
item is definite-length, and **map keys are sorted in bytewise lexicographic
order of their canonical-encoded key bytes** (each key is encoded, then entries
are ordered by comparing those byte strings byte by byte, with a shorter prefix
sorting first). It recurses into nested arrays and maps, so the whole structure
is canonicalized. A map with two keys that encode identically raises
`EncodeError`. On values without maps it is byte-for-byte identical to
`encode`. For example, a map with keys `10, 100, -1, "z", "aa"` always serializes
its keys in that order regardless of insertion order.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
encodes and decodes `Uint`/`Nint`/`Array`/`Tag` values, hex-dumps the raw CBOR
bytes, and contrasts `encode` (insertion-order map keys) with
`encodeCanonical` (RFC 8949 sorted map keys) (output is byte-identical
under MLton and Poly/ML):

```
-- Uint / Nint --
  encode (Uint 42) = 182a
  encode (Nint 9)  = 29  (CBOR value -10)
  decode back      = Uint 42, Nint 9

-- Map: encode (insertion order) vs encodeCanonical (RFC 8949 sorted) --
  encode          = a3617a010a02616103
  encodeCanonical = a30a02616103617a01

-- Array round-trip --
  encode (Array [1,2,3]) = 83010203
  decode round-trips      = true

-- Tagged datetime (tag 0 = RFC 3339 text date/time) --
  encode (Tag (0, ...)) = c074323031332d30332d32315432303a30343a30305a
```

## Testing

```
make test       # MLton
make test-poly  # Poly/ML
```

## License

MIT
