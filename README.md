# sml-deflate

[![CI](https://github.com/sjqtentacles/sml-deflate/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-deflate/actions/workflows/ci.yml)

Pure, I/O-free DEFLATE **decompression** for Standard ML:

- **`Inflate`** - [RFC 1951](https://www.rfc-editor.org/rfc/rfc1951) raw DEFLATE
  (stored, fixed-Huffman, and dynamic-Huffman blocks with LZ77 back-references).
- **`Zlib`** - [RFC 1950](https://www.rfc-editor.org/rfc/rfc1950) zlib and
  [RFC 1952](https://www.rfc-editor.org/rfc/rfc1952) gzip container wrappers,
  verifying the Adler-32 / CRC-32 + ISIZE trailers.

Everything is a deterministic `string -> string option` (NONE on malformed
input). Decode covers `Content-Encoding: gzip`/`deflate`. Encoding is future
work, consistent with the framework's documented follow-ups.

Builds and tests identically under **MLton** and **Poly/ML**. Vendors
[`sml-codec`](https://github.com/sjqtentacles/sml-codec) for CRC-32.

## API

```sml
(* Inflate *)
val inflate : string -> string option            (* raw DEFLATE *)

(* Zlib *)
val inflateZlib : string -> string option         (* RFC 1950 *)
val inflateGzip : string -> string option         (* RFC 1952 *)
val adler32     : string -> Word32.word           (* RFC 1950 9 *)
```

## Example

```sml
(* `gz` is a gzip-compressed byte string (e.g. from a Content-Encoding body) *)
val SOME plain = Zlib.inflateGzip gz

(* raw deflate stream *)
val SOME bytes = Inflate.inflate rawDeflate
```

## Notes / scope

- **Decode only.** The decoder is correctness-first (canonical Huffman with a
  simple per-bit symbol match), validated against `zlib`/`gzip` reference
  vectors. A faster table-driven decoder and an encoder are future work.
- Trailer checksums are verified: zlib Adler-32 and gzip CRC-32 + ISIZE; a
  mismatch yields `NONE`.

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**10 deterministic checks** against `zlib`/`gzip` reference vectors, green under
both compilers.

## Installation

```
require {
  github.com/sjqtentacles/sml-deflate
}
```

then `smlpkg sync`, or vendor under `lib/github.com/sjqtentacles/sml-deflate/`
and reference `sml-deflate.mlb`.

## Layout

```
lib/github.com/sjqtentacles/
  sml-deflate/
    inflate.{sig,sml}   RFC 1951 raw DEFLATE
    zlib.{sig,sml}      RFC 1950/1952 zlib & gzip wrappers + Adler-32
    sources.mlb sml-deflate.mlb
  sml-codec/            vendored dependency (committed)
test/                   Harness suite (10 checks)
```

## License

MIT. See [LICENSE](LICENSE).
