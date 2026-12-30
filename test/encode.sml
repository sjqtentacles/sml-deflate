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

  (* Byte values (i * mult) mod 256 for i = 0, 1, ..., taken from groups of
     (how many values, occurrences of each), in a seeded shuffled order. *)
  fun shuffled (seed, mult, groups) =
    let
      fun expand ([], _) = []
        | expand ((k, w) :: rest, i) =
            String.concat (List.tabulate (k, fn j =>
              repeat (str (Char.chr ((i + j) * mult mod 256)), w))) :: expand (rest, i + k)
      val s = String.concat (expand (groups, 0))
      val a = CharArray.tabulate (String.size s, fn i => String.sub (s, i))
      val st = ref (Word32.fromInt seed)
      fun loop i =
        if i <= 0 then ()
        else
          let
            val () = st := Word32.+ (Word32.* (!st, 0w1103515245), 0w12345)
            val r = Word32.toInt (Word32.andb (Word32.>> (!st, 0w8), 0wx7FFFFF))
            val j = r mod (i + 1)
            val t = CharArray.sub (a, i)
          in
            CharArray.update (a, i, CharArray.sub (a, j));
            CharArray.update (a, j, t); loop (i - 1)
          end
    in
      loop (CharArray.length a - 1);
      CharArraySlice.vector (CharArraySlice.full a)
    end

  (* The code-length alphabet of these needs a Huffman tree deeper than its
     7-bit limit by more than one unit of Kraft sum. *)
  val deepTrees =
    [ ("191 values", shuffled (205, 155, [(1,128),(2,64),(4,32),(9,16),(18,8),(34,4),(49,2),(74,1)]))
    , ("256 values", shuffled (3, 7, [(1,256),(1,128),(2,64),(5,32),(10,16),(22,8),(43,4),(65,2),(107,1)])) ]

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

      val () = section "length-limited code lengths keep the dynamic block"
      val () = List.app
                 (fn (label, x) =>
                    let val enc = Deflate.deflate {level = 6} x
                    in
                      checkBool ("round-trip " ^ label) (true, Inflate.inflate enc = SOME x);
                      (* below 95% of the input: neither stored nor fixed gets there *)
                      checkBool ("dynamic block used for " ^ label)
                        (true, String.size enc * 100 < String.size x * 95)
                    end)
                 deepTrees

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
