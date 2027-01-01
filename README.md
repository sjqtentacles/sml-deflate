# sml-deflate

[![CI](https://github.com/sjqtentacles/sml-deflate/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-deflate/actions/workflows/ci.yml)

Pure, I/O-free DEFLATE **compression and decompression** for Standard ML:

- **`Inflate`** - [RFC 1951](https://www.rfc-editor.org/rfc/rfc1951) raw DEFLATE
  decode (stored, fixed-Huffman, and dynamic-Huffman blocks with LZ77
  back-references), table-driven, with output limits and preset dictionaries.
- **`InflateStream`** - the same decoder for input that arrives in pieces (raw,
  zlib or gzip), with a typed error instead of a bare `NONE` and output limits
  for input that is not trusted.
- **`Deflate`** - RFC 1951 raw DEFLATE encode: LZ77 match finding (hash chains
  over a 32 KB window) plus Huffman coding. Emits whichever of stored,
  fixed-Huffman, or **dynamic-Huffman** blocks is smallest. Whole strings
  (`deflate`, `compress`) or a streaming encoder with sync and full flush.
- **`Zlib`** - [RFC 1950](https://www.rfc-editor.org/rfc/rfc1950) zlib and
  [RFC 1952](https://www.rfc-editor.org/rfc/rfc1952) gzip container wrappers,
  both directions: decoders verify the Adler-32 / CRC-32 + ISIZE trailers, and
  encoders emit them. Preset dictionaries, gzip header fields and members as
  data.

The whole-string decoders are deterministic `string -> string option` (NONE on
malformed input); encoders are deterministic `{level:int} -> string -> string`.
Output is valid DEFLATE that `zlib`/`gzip` (and this repo's own inflate) can
read, covering `Content-Encoding: gzip`/`deflate` in both directions.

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
val inflateWithDict     : {dict:string} -> string -> string option
val inflateFromWithDict : {dict:string} -> string * int -> (string * int) option
                  (* the stream was compressed with this preset dictionary *)

(* InflateStream: decode in pieces *)
datatype format = Raw | ZlibFmt | GzipFmt
datatype error  = Truncated | BadBlockType | BadStoredLength | BadHuffman
                | BadDistance | BadHeader | ChecksumMismatch | SizeMismatch
                | NeedDictionary of Word32.word | TrailingData
                | OutputLimit | OutputTooLarge
datatype 'a result = Ok of 'a | Err of error
type state                                         (* behaves as an immutable value *)
val init         : {format:format} -> state
val initWithDict : {format:format, dict:string} -> state
val withLimit    : {maxOutput:int} -> state -> state
                   (* at most maxOutput more bytes out, over all later calls *)
val feed         : state * string -> (string * state) result
val feedMax      : {maxOutput:int} -> state * string -> (string * state) result
                   (* feed, but Err OutputLimit if this call returns more *)
val finish       : state -> unit result            (* Err Truncated if not at the end *)
val isDone       : state -> bool
val decode       : {format:format} -> string -> string result   (* all at once *)
val decodeMax    : {format:format, maxOutput:int} -> string -> string result
val maxFeedOutput : int                            (* 2^31 - 1: the most one feed returns *)
val fits         : {limit:int, produced:int, more:int} -> bool
                   (* the overflow-free size check behind every limit *)
val errorToString : error -> string

(* Deflate *)
val deflate     : {level:int} -> string -> string  (* raw DEFLATE encode, one block *)
val compress    : {level:int} -> string -> string  (* same, block splitting + lazy matching *)
val deflateWithDict : {level:int, dict:string} -> string -> string
type encoder                                       (* streaming; a mutable object *)
datatype flush = SyncFlush | FullFlush
val start         : {level:int} -> encoder
val startWithDict : {level:int, dict:string} -> encoder
val write         : encoder * string -> string * encoder
val flush         : encoder * flush -> string * encoder
val finish        : encoder -> string

(* Zlib *)
val inflateZlib : string -> string option          (* RFC 1950 decode *)
val inflateZlibMax : {max:int} -> string -> {output:string, complete:bool} option
                  (* same, at most max bytes out; complete = false: stopped there *)
val inflateGzip : string -> string option          (* RFC 1952 decode *)
val deflateZlib : {level:int} -> string -> string  (* RFC 1950 encode *)
val gzip        : {level:int} -> string -> string  (* RFC 1952 encode *)
val adler32     : string -> Word32.word            (* RFC 1950 9 *)
val adler32Update : Word32.word * string -> Word32.word   (* in pieces, from 0w1 *)
val deflateZlibWithDict : {level:int, dict:string} -> string -> string
val inflateZlibWithDict : {dict:string} -> string -> string option
type gzHeader = {text:bool, mtime:Word32.word, xfl:int, os:int, extra:string option,
                 name:string option, comment:string option, hcrc:bool}
val defaultHeader : gzHeader
val gzipWith      : {level:int, header:gzHeader} -> string -> string option
val gunzipMembers : string -> (gzHeader * string) list option
```

`level` is `0` for stored (uncompressed) blocks, or `1`..`9` for increasing
match-chain search effort.

`deflate` and `compress` both write raw DEFLATE; they differ in how:

| | `deflate` | `compress`, `start`/`write`/`finish` |
|---|---|---|
| blocks | one for the whole input | a new one every 16384 symbols, each with its own codes |
| matching | greedy at every level | greedy at 1-3, lazy (RFC 1951 4) at 4-9 |
| chain links searched, levels 1..9 | 16, 32, 64, ..., 4096 | 4, 8, 32, 16, 32, 128, 256, 1024, 4096 |
| memory | input + symbols + output | 256 KB window buffer + one block, whatever the input size |
| output bytes | kept the same from release to release | may improve |

Within `compress` the levels trade time for size as zlib's do: on this
repository's own sources level 1 takes a ninth of the time of level 9 and gives
15% more output. Against `deflate` on the same sources: at levels 6-9
`compress` is about 3% smaller; at levels 1-5 it searches less than `deflate`
does and its output is larger.
`deflateZlib` and `gzip` use `deflate`; `gzipWith` and the dictionary encoders
use `compress`.

### Decoding in pieces

```sml
structure S = InflateStream
fun loop (st, out) =
  case readChunk () of                       (* your source of bytes *)
      NONE => (case S.finish st of
                   S.Ok () => SOME (String.concat (rev out))
                 | S.Err e => (print (S.errorToString e); NONE))
    | SOME chunk =>
        (case S.feed (st, chunk) of
             S.Ok (piece, st') => loop (st', piece :: out)
           | S.Err e => (print (S.errorToString e); NONE))
val result = loop (S.init {format = S.GzipFmt}, [])
```

The input may be cut anywhere. A state keeps a window buffer of at most 128 KB
(the last 32768 output bytes are what a stream can refer to) and running
checksums, not the input or the output. States behave as values: an old one
can be kept as a checkpoint and fed again.

Cost: a `feed` takes time in proportion to the bytes it consumes and the bytes
it returns, whatever the size of the pieces; it appends to the window buffer
and does not copy it. Measured on an 855 KB stream of text (4.7 MB out): 30 ms
in one piece and 150 ms one byte at a time under MLton, 41 ms and 208 ms under
Poly/ML; pieces of 16 bytes or more cost within a third of one piece.
Two bounded extras: a block header cut by the end of a piece (at most a few
hundred bytes) is read again with the next piece, and feeding an old state a
second time copies its window (up to 32 KB) once.

Limits: one `feed` of n bytes can return about 1032 n bytes, so for input that
is not trusted set a limit. `withLimit {maxOutput = m} st` bounds everything
the state will produce from then on, `feedMax` bounds one call, `decodeMax`
is `decode` with a limit; a stream that would pass the limit gives
`Err OutputLimit` and decoding stops there. Without a limit, a single call
that would return more than 2^31 - 1 bytes gives `Err OutputTooLarge` under
both compilers (feed smaller pieces to decode such a stream). No exception
escapes from `InflateStream`.

Errors in headers: `BadHeader` is reported as soon as the bytes fed cannot
begin a valid zlib or gzip header (a wrong first byte at once); `Truncated`
from `finish` means that everything fed so far is a valid beginning.

### Encoding in pieces

```sml
val e = Deflate.start {level = 6}
val (out1, e) = Deflate.write (e, chunk1)
val (out2, e) = Deflate.flush (e, Deflate.SyncFlush)  (* chunk1 now decodable *)
val (out3, e) = Deflate.write (e, chunk2)
val out4 = Deflate.finish e          (* out1 ^ out2 ^ out3 ^ out4 is the stream *)
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
compresses a repetitive text sample with `Deflate.deflate` at several levels,
round-trips it through `Inflate.inflate`, wraps it in zlib and gzip
containers and round-trips those, prints its Adler-32 checksum, and then shows
the streaming encoder, a sync flush, decoding in pieces with error reasons,
gzip header fields and a preset dictionary (output is byte-identical under
MLton and Poly/ML):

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

Deflate.compress (blocks of their own, lazy matching), 22353 bytes of text:
  level 1: 4244 bytes
  level 4: 3728 bytes
  level 6: 3286 bytes
  level 9: 3213 bytes
  written 1000 bytes at a time, same output: true

Sync flush (Deflate.flush):
  21 bytes sent, ending in 00 00 FF FF: true
  the receiver already has: "first message; "

InflateStream (gzip, 16 bytes at a time):
  whole file: ok, 360 bytes
  two members: ok, 720 bytes
  cut short: error: truncated stream
  damaged CRC: error: incorrect data check
  a zip file, first 2 bytes: error: invalid header
  limit of 1000 bytes: ok, 360 bytes
  limit of 100 bytes: error: more output than the limit allows

gzip header as data (Zlib.gzipWith, Zlib.gunzipMembers):
  member: name fox.txt, mtime 1577836800, 360 bytes
  member: name (none), mtime 0, 360 bytes

Preset dictionary (RFC 1950 2.2):
  record: 67 bytes; zlib: 62 bytes; zlib with dictionary: 32 bytes
  decoded with the dictionary: true
  without it: preset dictionary needed (Adler-32 B1160FB6)
```

## Notes / scope

- **Encode and decode.** The encoder is correctness-first: greedy LZ77 with
  hash-chain match finding, length-limited (15-bit) canonical Huffman, and
  per-input block-type selection (stored / fixed / dynamic). Higher `level`
  values search longer match chains. Output round-trips through this repo's
  inflate and is accepted by `python3 -c "import zlib; zlib.decompress(...)"`.
- The decoder is table-driven: a bit buffer, a 9-bit (literal/length) and
  6-bit (distance) lookup table per code with the canonical first-code arrays
  for longer codes, fixed tables built once, block copies for matches. It is
  validated against streams written by `zlib` (levels 0-9, many-block and
  flushed streams, preset dictionaries) and by the `gzip` command.
- `Deflate.compress` and the streaming encoder split the input into blocks
  and, from level 4, match lazily; see the table above. How hard they search
  is tuned as in zlib 1.2.12 (`deflate.c`): the four search parameters per
  level and which levels match lazily (zlib's `configuration_table`), the
  4096-byte limit on the distance of a 3-byte match (`TOO_FAR`), and the rule
  that a quarter of the chain is searched once the previous match is "good".
  These values and rules are taken from zlib; no zlib code is used. See
  [License](#license) for zlib's notice.
- `Inflate.inflate` stops at the end of the final block and ignores what
  follows (`inflateFrom` tells where that is); the container decoders and
  `InflateStream` reject leftover bytes.
- Whole-string functions hold the input and the output in memory.
  `InflateStream` and `Deflate.start` hold a window and the current block.
- Very large outputs. The whole-string decoders return what the compiler's
  strings can hold: measured with a stream of zeros, MLton gives `SOME` for
  2^31 - 1 bytes of output and `NONE` for 2^31, and Poly/ML (64-bit) gives
  `SOME` for both. `InflateStream` is the same under both: at most 2^31 - 1
  bytes per call, `Err OutputTooLarge` beyond.
- gzip output is deterministic: `gzip` and `defaultHeader` write MTIME 0 and
  OS 255 (unknown).
- Corrupt input that `zlib` rejects is rejected here too: a stored block whose
  NLEN does not match, over-subscribed or incomplete Huffman code sets, reserved
  gzip flags, a wrong gzip header CRC, a window size above 32 KB, and bytes left
  over around a trailer. Streams that need a preset dictionary yield `NONE`.
- A small hostile stream can expand about 1000 times. For untrusted input use
  `inflateMax` or `inflateZlibMax`: they stop at the given output size and return
  the bytes so far, with the rest of the stream and its checksum unchecked.
  In `InflateStream` use `withLimit`, `feedMax` or `decodeMax`, which answer
  `Err OutputLimit` instead.
- `inflateGzip` decodes every member of a multi-member file and concatenates them;
  `gunzipMembers` returns them one by one with their header fields.
- Not supported: Deflate64, window sizes below 32 KB on encode (smaller
  declared windows are accepted on decode), compression strategies.
- Trailer checksums are verified on decode (zlib Adler-32, gzip CRC-32 +
  ISIZE; a mismatch yields `NONE`) and emitted on encode.

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**548 deterministic checks** - the original `zlib`/`gzip` reference vectors
plus encode round-trips (`inflate o deflate`, `inflateZlib o deflateZlib`,
`inflateGzip o gzip`) across levels 0/1/6/9 over empty, short, repetitive,
binary, random-ish, and >64 KB inputs, the stored-block framing, and malformed
streams and headers that must be rejected, and output limits; streams written
by zlib and the gzip command, one bad stream per error, block and distance
boundaries, pinned encoder output, every split point of several streams through
`InflateStream`, the streaming encoder under every chunking tried, flushes,
dictionaries and gzip headers; output limits of the streaming decoder at the
sizes where its buffer grows and slides, checkpoints fed again, a stream fed
one byte at a time within a time bound, and encoder output (`compress` at
several levels, flushes, dictionaries, `gzipWith`) pinned after zlib 1.2.12
decoded it. Green under both compilers.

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
    inflate.{sig,sml}   RFC 1951 raw DEFLATE decode; InflateStream
    deflate.{sig,sml}   RFC 1951 raw DEFLATE encode (LZ77 + Huffman), streaming encoder
    zlib.{sig,sml}      RFC 1950/1952 zlib & gzip wrappers + Adler-32
    sources.mlb sml-deflate.mlb
  sml-codec/            vendored dependency (committed)
test/                   Harness suite (548 checks)
```

## License

MIT. See [LICENSE](LICENSE).

The streaming encoder's search parameters (see Notes) are taken from zlib
1.2.12, whose notice is:

```
Copyright (C) 1995-2022 Jean-loup Gailly and Mark Adler

This software is provided 'as-is', without any express or implied
warranty.  In no event will the authors be held liable for any damages
arising from the use of this software.

Permission is granted to anyone to use this software for any purpose,
including commercial applications, and to alter it and redistribute it
freely, subject to the following restrictions:

1. The origin of this software must not be misrepresented; you must not
   claim that you wrote the original software. If you use this software
   in a product, an acknowledgment in the product documentation would be
   appreciated but is not required.
2. Altered source versions must be plainly marked as such, and must not be
   misrepresented as being the original software.
3. This notice may not be removed or altered from any source distribution.

Jean-loup Gailly        Mark Adler
jloup@gzip.org          madler@alumni.caltech.edu
```

The same notice is in the comment above the streaming encoder in
`deflate.sml`, so it travels with a vendored copy of the sources.
