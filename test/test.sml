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

      val () = section "stored block length check (RFC 1951 3.2.4)"
      val () = checkBool "NLEN not the complement of LEN"
                 (true, Inflate.inflate "\001\003\000\000\000abc" = NONE)
      val () = checkBool "NLEN low byte off by one bit"
                 (true, Inflate.inflate "\001\003\000\253\255abc" = NONE)
      val () = checkBool "NLEN high byte off by one bit"
                 (true, Inflate.inflate "\001\003\000\252\254abc" = NONE)

      (* Hand-built dynamic blocks; for each, zlib gives the verdict named. *)
      val () = section "dynamic block code sets (RFC 1951 3.2.7)"
      fun good name (s, out) = checkBool name (true, Inflate.inflate s = SOME out)
      fun bad name s = checkBool name (true, Inflate.inflate s = NONE)
      val () = good "no distance codes"
                 ("\005\224\001\009\000\000\000\128\032\248\127\181\008", "\000")
      val () = good "a single 1-bit distance code"
                 ("\005\224\001\009\000\000\000\128\032\248\127\181\010", "\000")
      val () = good "30 distance codes"
                 ("\005\253\001\009\000\000\000\128\032\248\127\181\046\017", "\000")
      val () = bad "31 distance codes"
                 "\005\254\001\009\000\000\000\128\032\248\127\181\062\017"
      val () = bad "288 literal/length codes"
                 "\253\224\129\008\000\000\000\000\032\248\091\175\002"
      val () = bad "a single 2-bit distance code"
                 "\005\224\001\009\000\000\000\128\032\248\127\181\009"
      val () = bad "over-subscribed literal/length set"
                 "\005\224\001\009\000\000\000\128\032\084\253\255\044\013"
      val () = bad "incomplete literal/length set"
                 "\005\224\001\009\000\000\000\128\032\244\127\181\010"
      val () = bad "no end-of-block code"
                 "\005\224\001\009\000\000\000\128\032\232\255\211\040"
      val () = bad "over-subscribed code-length set"
                 "\005\224\001\009\000\000\000\064\032\156\127\212\047"
      val () = bad "incomplete code-length set"
                 "\005\224\001\013\000\000\000\128\032\208\063\053\008"
      val () = bad "repeat 16 past the last length"
                 "\005\224\005\009\000\000\000\000\032\248\127\181\033"
      val () = bad "repeat 17 past the last length"
                 "\005\224\033\009\000\000\000\000\032\248\127\181\065"
      val () = bad "repeat 18 past the last length"
                 "\005\224\001\009\000\000\000\128\032\248\127\181\003\004"

      val () = section "stream end and trailing data"
      val () = checkBool "inflateFrom reports the next index"
                 (true, Inflate.inflateFrom ("xy" ^ raw ^ "zz", 2)
                          = SOME (msg, 2 + String.size raw))
      val () = checkBool "inflateFrom past the end"
                 (true, Inflate.inflateFrom (raw, String.size raw) = NONE)
      val () = checkBool "inflateFrom negative start"
                 (true, Inflate.inflateFrom (raw, ~1) = NONE)
      val () = checkBool "inflate ignores bytes after the final block"
                 (true, Inflate.inflate (raw ^ "zz") = SOME msg)
      fun insert (s, fromEnd, x) =
        String.substring (s, 0, String.size s - fromEnd) ^ x
        ^ String.extract (s, String.size s - fromEnd, NONE)
      val () = checkBool "zlib: junk before the trailer"
                 (true, Zlib.inflateZlib (insert (zlib, 4, "JUNK")) = NONE)
      val () = checkBool "zlib: junk after the trailer"
                 (true, Zlib.inflateZlib (zlib ^ "J") = NONE)
      val () = checkBool "zlib: trailer cut short"
                 (true, Zlib.inflateZlib (String.substring (zlib, 0, String.size zlib - 1)) = NONE)
      val () = checkBool "gzip: junk before the trailer"
                 (true, Zlib.inflateGzip (insert (gzip, 8, "JUNK")) = NONE)
      val () = checkBool "gzip: junk after the trailer"
                 (true, Zlib.inflateGzip (gzip ^ "J") = NONE)

      val () = section "gzip members (RFC 1952 2.2)"
      val () = checkBool "two members concatenate"
                 (true, Zlib.inflateGzip (gzip ^ gzip) = SOME (msg ^ msg))
      val () = checkBool "different members concatenate in order"
                 (true, Zlib.inflateGzip (gzip ^ Zlib.gzip {level = 0} "abc" ^ Zlib.gzip {level = 9} "")
                          = SOME (msg ^ "abc"))
      val () = checkBool "second member corrupt"
                 (true, Zlib.inflateGzip (gzip ^ insert (gzip, 8, "J")) = NONE)
      val () = checkBool "second member truncated"
                 (true, Zlib.inflateGzip (gzip ^ String.substring (gzip, 0, 20)) = NONE)

      val () = section "container header fields"
      fun setByte (s, i, c) =
        String.substring (s, 0, i) ^ str c ^ String.extract (s, i + 1, NONE)
      val () = List.app
                 (fn (name, c) =>
                    checkBool ("gzip: reserved FLG bit " ^ name)
                      (true, Zlib.inflateGzip (setByte (gzip, 3, c)) = NONE))
                 [("5", #"\032"), ("6", #"\064"), ("7", #"\128")]
      (* FEXTRA "ABC", FNAME "n" and FHCRC; zlib accepts this header *)
      val fullHeader = "\031\139\008\014\000\000\000\000\002\255\003\000ABCn\000"
      val afterHeader = String.extract (gzip, 10, NONE)
      val () = checkBool "gzip: good header CRC16"
                 (true, Zlib.inflateGzip (fullHeader ^ "\089\164" ^ afterHeader) = SOME msg)
      val () = checkBool "gzip: bad header CRC16"
                 (true, Zlib.inflateGzip (fullHeader ^ "\089\165" ^ afterHeader) = NONE)
      val zlibBody = String.extract (zlib, 2, NONE)
      val () = checkBool "zlib: smallest window (CINFO 0)"
                 (true, Zlib.inflateZlib ("\008\029" ^ zlibBody) = SOME msg)
      val () = checkBool "zlib: window size above 32K (CINFO 8)"
                 (true, Zlib.inflateZlib ("\136\028" ^ zlibBody) = NONE)
      val () = checkBool "zlib: preset dictionary required (FDICT)"
                 (true, Zlib.inflateZlib ("\120\032\000\000\000\001" ^ zlibBody) = NONE)

      val () = section "output limit (inflateMax, inflateZlibMax)"
      fun whole (s, start, m, out, next) =
        Inflate.inflateMax {max = m} (s, start) = SOME {output = out, next = SOME next}
      fun cut (s, start, m, out) =
        Inflate.inflateMax {max = m} (s, start) = SOME {output = out, next = NONE}
      fun limits (name, s, out) =
        let
          val n = String.size out
          val padded = "xy" ^ s ^ "zz"
          val next = 2 + String.size s
        in
          checkBool (name ^ ": limit = size") (true, whole (padded, 2, n, out, next));
          checkBool (name ^ ": limit = size + 1") (true, whole (padded, 2, n + 1, out, next));
          checkBool (name ^ ": limit = size - 1")
            (true, cut (padded, 2, n - 1, String.substring (out, 0, n - 1)));
          checkBool (name ^ ": every smaller limit gives that prefix")
            (true, List.all (fn m => cut (s, 0, m, String.substring (out, 0, m)))
                     (List.tabulate (Int.min (n, 60), fn m => m)))
        end
      (* final block of the stream: its type is in bits 1 and 2 *)
      fun blockType s = Char.ord (String.sub (s, 0)) div 2 mod 4
      val long = String.concat (List.tabulate (400, fn i => Int.toString (i * i) ^ ","))
      val dynamic = Deflate.deflate {level = 9} long
      val () = checkIntList "stored, fixed and dynamic blocks"
                 ([0, 1, 2], List.map blockType [storedAbc, raw, dynamic])
      val () = limits ("stored", storedAbc, "abc")
      val () = limits ("fixed", raw, msg)
      val () = limits ("dynamic", dynamic, long)
      (* a non-final stored block, then a fixed one *)
      val () = limits ("two blocks", "\000" ^ String.extract (storedAbc, 1, NONE) ^ raw,
                       "abc" ^ msg)
      val () = checkBool "limit 0, empty stream"
                 (true, whole ("\003\000", 0, 0, "", 2))
      val () = checkBool "negative limit counts as 0"
                 (true, cut (raw, 0, ~5, "") andalso whole ("\003\000", 0, ~5, "", 2))
      val () = checkBool "malformed before the limit"
                 (true, Inflate.inflateMax {max = 100} ("\243\072", 0) = NONE
                        andalso Inflate.inflateMax {max = 100} (raw, ~1) = NONE)

      (* the output buffer starts at 1024 bytes and doubles up to the limit *)
      val data = String.concat (List.tabulate (1100, fn i => Int.toString (i * i mod 9973)))
      val packed = Deflate.deflate {level = 6} data
      val () = checkBool "limits around the sizes the output buffer grows through"
                 (true, String.size data > 4000 andalso
                        List.all (fn m => cut (packed, 0, m, String.substring (data, 0, m)))
                          [1023, 1024, 1025, 1500, 2047, 2048, 2049, 3000]
                        andalso whole (packed, 0, valOf Int.maxInt, data, String.size packed))

      fun zmax (m, s) = Zlib.inflateZlibMax {max = m} s
      val size = String.size msg
      val () = checkBool "zlib: limit = size, size + 1"
                 (true, List.all (fn m => zmax (m, zlib) = SOME {output = msg, complete = true})
                          [size, size + 1])
      val () = checkBool "zlib: limit = size - 1"
                 (true, zmax (size - 1, zlib)
                        = SOME {output = String.substring (msg, 0, size - 1), complete = false})
      val () = checkBool "zlib: trailer checked only if the stream ends within the limit"
                 (true, zmax (size, corruptZlib) = NONE
                        andalso zmax (size, zlib ^ "J") = NONE
                        andalso zmax (size - 1, corruptZlib) = zmax (size - 1, zlib))
      val () = checkBool "zlib: bad header"
                 (true, zmax (3, "\120\032\000\000\000\001" ^ zlibBody) = NONE
                        andalso zmax (3, "") = NONE)

      (* Fixed block: a zero byte, then matches of length 258 at distance 1, 8 to
         every 13 bytes, never ending. 1.3 MB that inflate to 206 MB. *)
      val bomb =
        "\099\024\005\163\096\020\140\130\081\048\010\070\193\040"
        ^ String.concat (List.tabulate (100000, fn _ =>
            "\024\005\163\096\020\140\130\081\048\010\070\193\040"))
      val () = checkBool "highly compressed stream stops at a small limit"
                 (true, cut (bomb, 0, 1000, CharVector.tabulate (1000, fn _ => #"\000")))
    in
      ()
    end
end
