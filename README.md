# sml-deflate

[![CI](https://github.com/sjqtentacles/sml-deflate/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-deflate/actions/workflows/ci.yml)

Pure, I/O-free DEFLATE **compression and decompression** for Standard ML:

- **`Inflate`** - [RFC 1951](https://www.rfc-editor.org/rfc/rfc1951) raw DEFLATE
  decode (stored, fixed-Huffman, and dynamic-Huffman blocks with LZ77
  back-references).
- **`Deflate`** - RFC 1951 raw DEFLATE encode: LZ77 match finding (hash chains
  over a 32 KB window) plus Huffman coding. Emits whichever of stored,
  fixed-Huffman, or **dynamic-Huffman** blocks is smallest.
- **`Zlib`** - [RFC 1950](https://www.rfc-editor.org/rfc/rfc1950) zlib and
  [RFC 1952](https://www.rfc-editor.org/rfc/rfc1952) gzip container wrappers,
  both directions: decoders verify the Adler-32 / CRC-32 + ISIZE trailers, and
  encoders emit them.

Decoders are deterministic `string -> string option` (NONE on malformed input);
encoders are deterministic `{level:int} -> string -> string`. Output is valid
DEFLATE that `zlib`/`gzip` (and this repo's own inflate) can read, covering
`Content-Encoding: gzip`/`deflate` in both directions.

Builds and tests identically under **MLton** and **Poly/ML**. Vendors
[`sml-codec`](https://github.com/sjqtentacles/sml-codec) for CRC-32.

## API

```sml
(* Inflate *)
val inflate     : string -> string option         (* raw DEFLATE decode *)
val inflateFrom : string * int -> (string * int) option
                  (* same, from a byte index; also returns the index after it *)
val inflateMax  : {max:int} -> string * int -> {output:string, next:int option} option
                  (* same, at most max bytes out; next = NONE: stopped there *)

(* Deflate *)
val deflate     : {level:int} -> string -> string  (* raw DEFLATE encode *)

(* Zlib *)
val inflateZlib : string -> string option          (* RFC 1950 decode *)
val inflateZlibMax : {max:int} -> string -> {output:string, complete:bool} option
                  (* same, at most max bytes out; complete = false: stopped there *)
val inflateGzip : string -> string option          (* RFC 1952 decode *)
val deflateZlib : {level:int} -> string -> string  (* RFC 1950 encode *)
val gzip        : {level:int} -> string -> string  (* RFC 1952 encode *)
val adler32     : string -> Word32.word            (* RFC 1950 9 *)
```

`level` is `0` for stored (uncompressed) blocks, or `1`..`9` for increasing
match-chain search effort.

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
compresses a repetitive text sample with `Deflate.deflate` at several levels,
round-trips it through `Inflate.inflate`, wraps it in zlib and gzip
containers and round-trips those, and prints its Adler-32 checksum (output is
byte-identical under MLton and Poly/ML):

```
Sample text: 360 bytes

Raw DEFLATE (RFC 1951):
  level 0: 365 bytes
  level 1: 50 bytes
  level 6: 50 bytes
  level 9: 50 bytes
  round-trip (level 9) matches original: true

zlib container (RFC 1950):
  deflateZlib level 6: 56 bytes
  round-trip matches original: true

gzip container (RFC 1952):
  gzip level 6: 68 bytes
  round-trip matches original: true

Adler-32 checksum of sample: 2FC08239
```

## Notes / scope

- **Encode and decode.** The encoder is correctness-first: greedy LZ77 with
  hash-chain match finding, length-limited (15-bit) canonical Huffman, and
  per-input block-type selection (stored / fixed / dynamic). Higher `level`
  values search longer match chains. Output round-trips through this repo's
  inflate and is accepted by `python3 -c "import zlib; zlib.decompress(...)"`.
- The decoder is correctness-first too (canonical Huffman with a simple
  per-bit symbol match), validated against `zlib`/`gzip` reference vectors.
  A faster table-driven codec is future work.
- Corrupt input that `zlib` rejects is rejected here too: a stored block whose
  NLEN does not match, over-subscribed or incomplete Huffman code sets, reserved
  gzip flags, a wrong gzip header CRC, a window size above 32 KB, and bytes left
  over around a trailer. Streams that need a preset dictionary yield `NONE`.
- A small hostile stream can expand about 1000 times. For untrusted input use
  `inflateMax` or `inflateZlibMax`: they stop at the given output size and return
  the bytes so far, with the rest of the stream and its checksum unchecked.
- `inflateGzip` decodes every member of a multi-member file and concatenates them.
- Trailer checksums are verified on decode (zlib Adler-32, gzip CRC-32 +
  ISIZE; a mismatch yields `NONE`) and emitted on encode.

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**200 deterministic checks** - the original `zlib`/`gzip` reference vectors
plus encode round-trips (`inflate o deflate`, `inflateZlib o deflateZlib`,
`inflateGzip o gzip`) across levels 0/1/6/9 over empty, short, repetitive,
binary, random-ish, and >64 KB inputs, the stored-block framing, and malformed
streams and headers that must be rejected, and output limits. Green under both compilers.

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
    inflate.{sig,sml}   RFC 1951 raw DEFLATE decode
    deflate.{sig,sml}   RFC 1951 raw DEFLATE encode (LZ77 + Huffman)
    zlib.{sig,sml}      RFC 1950/1952 zlib & gzip wrappers + Adler-32
    sources.mlb sml-deflate.mlb
  sml-codec/            vendored dependency (committed)
test/                   Harness suite (200 checks)
```

## License

MIT. See [LICENSE](LICENSE).
