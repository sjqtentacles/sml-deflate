(* inflate.sig

   RFC 1951 DEFLATE decompression (inflate). Pure: takes the raw deflate
   stream as a byte string and returns the decompressed bytes, or NONE on a
   malformed stream. Supports stored, fixed-Huffman, and dynamic-Huffman
   blocks with LZ77 back-references. *)

signature INFLATE =
sig
  (* Inflate a raw DEFLATE (RFC 1951) byte string. NONE on malformed input. *)
  val inflate : string -> string option

  (* [inflateFrom (s, start)] inflates the raw DEFLATE stream that begins at
     byte [start] of [s] and may be followed by other data: SOME (output, next)
     where [next] is the index just after the last byte the stream touches, or
     NONE on malformed input. For container formats that store a trailer or
     another member after the stream. *)
  val inflateFrom : string * int -> (string * int) option
end
