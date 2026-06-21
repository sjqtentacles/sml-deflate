(* Tests for sml-deflate. Vectors generated with Python's zlib/gzip
   (deterministic, mtime=0). *)

structure DeflateTests =
struct
  open Harness

  val msg = "Hello, Hello, Hello, DEFLATE world!"

  (* raw DEFLATE (wbits=-15) of `msg` *)
  val raw = "\243\072\205\201\201\215\081\240\064\161\092\092\221\124\028\067\092\021\202\243\139\114\082\020\001"
  (* zlib (RFC 1950) of `msg` *)
  val zlib = "\120\218\243\072\205\201\201\215\081\240\064\161\092\092\221\124\028\067\092\021\202\243\139\114\082\020\001\202\205\011\031"
  (* gzip (RFC 1952) of `msg`, mtime=0 *)
  val gzip = "\031\139\008\000\000\000\000\000\002\255\243\072\205\201\201\215\081\240\064\161\092\092\221\124\028\067\092\021\202\243\139\114\082\020\001\189\201\250\253\035\000\000\000"
  (* stored (uncompressed) DEFLATE block of "abc" *)
  val storedAbc = "\001\003\000\252\255\097\098\099"

  fun run () =
    let
      val () = section "raw inflate (fixed/dynamic Huffman)"
      val () = checkBool "inflate raw" (true, Inflate.inflate raw = SOME msg)

      val () = section "stored block"
      val () = checkBool "inflate stored" (true, Inflate.inflate storedAbc = SOME "abc")

      val () = section "zlib wrapper (RFC 1950)"
      val () = checkBool "inflateZlib" (true, Zlib.inflateZlib zlib = SOME msg)

      val () = section "gzip wrapper (RFC 1952)"
      val () = checkBool "inflateGzip" (true, Zlib.inflateGzip gzip = SOME msg)

      val () = section "Adler-32 (RFC 1950 vectors)"
      (* Adler-32("") = 1; Adler-32("Wikipedia") = 0x11E60398 *)
      val () = checkBool "adler empty" (true, Zlib.adler32 "" = 0w1)
      val () = checkBool "adler Wikipedia" (true, Zlib.adler32 "Wikipedia" = 0wx11E60398)

      val () = section "malformed inputs rejected"
      val () = checkBool "truncated raw" (true, Inflate.inflate "\243\072" = NONE)
      val () = checkBool "bad zlib header" (true, Zlib.inflateZlib "\000\000\000\000\000\000" = NONE)
      val () = checkBool "bad gzip magic"
                 (true, Zlib.inflateGzip "\000\000\008\000\000\000\000\000\000\000\000\000\000\000\000\000\000\000" = NONE)
      (* corrupt the zlib trailer -> checksum mismatch *)
      val corruptZlib =
        String.substring (zlib, 0, String.size zlib - 1) ^ "\000"
      val () = checkBool "zlib checksum mismatch" (true, Zlib.inflateZlib corruptZlib = NONE)
    in
      ()
    end
end
