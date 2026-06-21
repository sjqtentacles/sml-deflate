(* encode.sml

   Tests for the DEFLATE compression (encode) side: Deflate.deflate plus the
   Zlib.deflateZlib / Zlib.gzip container wrappers. The core property is
   round-tripping: our own encoder, decoded by this repo's existing inflate,
   must reproduce the original bytes for every supported level. We also pin
   the stored-block (level 0) framing and round-trip the zlib/gzip wrappers
   through their matching decoders. *)

structure EncodeTests =
struct
  open Harness

  (* Levels we exercise: 0 (stored), a fast level, the default, and max. *)
  val levels = [0, 1, 6, 9]

  (* A tiny deterministic LCG so the "random-ish" inputs are reproducible and
     identical across compilers (pure integer arithmetic, no Random/clock). *)
  fun randStr (seed, n) =
    let
      val a = CharArray.array (n, #"\000")
      val st = ref (Word32.fromInt seed)        (* Word32 wraps mod 2^32 *)
      fun loop i =
        if i >= n then ()
        else
          let
            val x = Word32.+ (Word32.* (!st, 0w1103515245), 0w12345)
            val () = st := x
            val byte = Word32.toInt (Word32.andb (Word32.>> (x, 0w16), 0wxFF))
          in
            CharArray.update (a, i, Char.chr byte); loop (i + 1)
          end
    in
      loop 0;
      CharArraySlice.vector (CharArraySlice.slice (a, 0, SOME n))
    end

  fun repeat (s, k) = String.concat (List.tabulate (k, fn _ => s))

  val allBytes = String.implode (List.tabulate (256, fn i => Char.chr i))

  (* Named corpus covering the cases called out in the task. *)
  val corpus =
    [ ("empty",        "")
    , ("one byte",     "a")
    , ("abc",          "abc")
    , ("short text",   "Hello, Hello, Hello, DEFLATE world!")
    , ("repetitive",   repeat ("ab", 5000))               (* 10 KB *)
    , ("long run",     repeat ("x", 70000))               (* 70 KB, >64 KB *)
    , ("binary 256",   allBytes)
    , ("binary big",   repeat (allBytes, 300))            (* ~76 KB binary *)
    , ("randomish",    randStr (1, 70000))                (* 70 KB, >64 KB *)
    , ("mixed text",   repeat ("The quick brown fox jumps over the lazy dog. ", 400)) ]

  fun roundTrip label x =
    List.app
      (fn lvl =>
         let
           val enc = Deflate.deflate {level = lvl} x
           val dec = Inflate.inflate enc
         in
           checkBool
             ("inflate(deflate L" ^ Int.toString lvl ^ ") " ^ label)
             (true, dec = SOME x)
         end)
      levels

  fun run () =
    let
      val () = section "raw DEFLATE round-trip (Inflate.inflate o Deflate.deflate)"
      val () = List.app (fn (label, x) => roundTrip label x) corpus

      val () = section "stored block framing (level 0)"
      (* level 0 of "abc": BFINAL=1,BTYPE=00, LEN=3, NLEN=~3, then abc *)
      val () = checkBool "deflate L0 abc framing"
                 (true, Deflate.deflate {level = 0} "abc" = "\001\003\000\252\255\097\098\099")
      val () = checkBool "deflate L0 empty framing"
                 (true, Deflate.deflate {level = 0} "" = "\001\000\000\255\255")

      val () = section "zlib wrapper round-trip (RFC 1950)"
      val () = List.app
                 (fn (label, x) =>
                    List.app
                      (fn lvl =>
                         checkBool
                           ("inflateZlib(deflateZlib L" ^ Int.toString lvl ^ ") " ^ label)
                           (true, Zlib.inflateZlib (Zlib.deflateZlib {level = lvl} x) = SOME x))
                      levels)
                 corpus

      val () = section "gzip wrapper round-trip (RFC 1952)"
      val () = List.app
                 (fn (label, x) =>
                    List.app
                      (fn lvl =>
                         checkBool
                           ("inflateGzip(gzip L" ^ Int.toString lvl ^ ") " ^ label)
                           (true, Zlib.inflateGzip (Zlib.gzip {level = lvl} x) = SOME x))
                      levels)
                 corpus
    in
      ()
    end
end
