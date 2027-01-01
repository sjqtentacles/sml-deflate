(* features.sml

   Tests for the incremental decoder (InflateStream), the streaming encoder
   (Deflate.start / write / flush / finish, Deflate.compress), preset
   dictionaries and gzip headers as data. Checks that sweep many cases (every
   split point, every length) report one line for the whole sweep. *)

structure FeatureTests =
struct
  open Harness
  structure S = InflateStream
  structure V = VectorTests

  val randStr = EncodeTests.randStr
  fun repeat (s, k) = String.concat (List.tabulate (k, fn _ => s))

  (* Deterministic prose-like text: words picked by a small generator. *)
  val words = Vector.fromList
    ["the ", "stream ", "of ", "bytes ", "is ", "cut ", "into ", "blocks, ",
     "each ", "with ", "a ", "Huffman ", "code ", "built ", "from ", "its ",
     "own ", "symbols; ", "matches ", "point ", "back ", "at ", "most ",
     "32768 ", "positions.\n", "A ", "decoder ", "needs ", "only ", "that ",
     "window ", "and "]
  fun text (seed, n) =
    let
      val st = ref (Word32.fromInt seed)
      fun next () =
        ( st := Word32.+ (Word32.* (!st, 0w1103515245), 0w12345)
        ; Word32.toInt (Word32.andb (Word32.>> (!st, 0w16), 0wx7FFF)) )
      (* squaring skews the choice, as word frequencies are skewed *)
      fun word () = let val r = next () mod 32 in Vector.sub (words, (r * r) div 32) end
    in
      String.concat (List.tabulate (n, fn _ => word ()))
    end

  (* An input of exactly [n] bytes: random bytes for even n, text for odd n.
     Every word has at least two characters, so n words are always enough. *)
  fun lengthInput n =
    if n mod 2 = 0 then randStr (n, n) else String.substring (text (n, n), 0, n)

  fun ok (S.Ok x) = SOME x
    | ok (S.Err _) = NONE

  (* feed the pieces in order, then finish *)
  fun feedAll (st, pieces) =
    let
      fun go (st, [], acc) =
            (case S.finish st of
                 S.Ok () => S.Ok (String.concat (List.rev acc))
               | S.Err e => S.Err e)
        | go (st, p :: ps, acc) =
            (case S.feed (st, p) of
                 S.Ok (out, st') => go (st', ps, out :: acc)
               | S.Err e => S.Err e)
    in
      go (st, pieces, [])
    end
  fun pieces (s, k) =
    if s = "" then []
    else if String.size s <= k then [s]
    else String.substring (s, 0, k) :: pieces (String.extract (s, k, NONE), k)
  fun splits s = List.tabulate (String.size s + 1, fn k =>
                   [String.substring (s, 0, k), String.extract (s, k, NONE)])

  (* compress through the streaming interface, cutting the input into pieces
     of the given sizes (used in rotation) *)
  fun chunked (level, s, sizes) =
    let
      val sizes = Vector.fromList sizes
      fun go (off, e, acc, i) =
        if off >= String.size s
        then String.concat (List.rev (Deflate.finish e :: acc))
        else
          let
            val k = Int.min (String.size s - off,
                             Vector.sub (sizes, i mod Vector.length sizes))
            val (out, e) = Deflate.write (e, String.substring (s, off, k))
          in
            go (off + k, e, out :: acc, i + 1)
          end
    in
      go (0, Deflate.start {level = level}, [], 0)
    end

  fun run () =
    let
      val prose = text (7, 6000)                         (* about 30 KB *)
      val mixed = String.concat [text (1, 4000), randStr (5, 20000),
                                 repeat ("0123456789", 2000), text (2, 4000)]

      (* ================= InflateStream ================= *)
      val () = section "InflateStream: any way of cutting the input"
      fun everySplit (name, fmt, stream, want) =
        checkBool (name ^ ": every split point")
          (true, List.all (fn ps => ok (feedAll (S.init {format = fmt}, ps)) = SOME want)
                          (splits stream))
      fun byteWise (name, fmt, stream, want) =
        checkBool (name ^ ": one byte at a time")
          (true, ok (feedAll (S.init {format = fmt}, pieces (stream, 1))) = SOME want)
      val cases =
        [ ("zlib level 6", S.ZlibFmt, V.zlibL6, V.t1)
        , ("gzip with all header fields", S.GzipFmt, V.gzipAllFields, V.t1)
        , ("raw, many blocks", S.Raw, V.rawMulti, V.t2)
        , ("raw, flush points", S.Raw, V.rawFlushed, V.t2)
        , ("zlib stored", S.ZlibFmt, V.zlibL0, V.t1)
        , ("two gzip members", S.GzipFmt, V.gzipNamed ^ V.gzipCmd9, V.t1 ^ V.t1) ]
      val () = List.app everySplit cases
      val () = List.app byteWise cases
      val () = checkBool "pieces of 2, 3, 5, 7, 11 and 64 bytes"
                 (true, List.all
                          (fn k => ok (feedAll (S.init {format = S.Raw},
                                                pieces (V.rawMulti, k))) = SOME V.t2)
                          [2, 3, 5, 7, 11, 64])
      val small = Zlib.gzip {level = 6} V.msg
      val () = checkBool "every cut into three pieces (small gzip file)"
                 (true, List.all
                          (fn i =>
                             List.all
                               (fn j =>
                                  ok (feedAll (S.init {format = S.GzipFmt},
                                        [String.substring (small, 0, i),
                                         String.substring (small, i, j - i),
                                         String.extract (small, j, NONE)])) = SOME V.msg)
                               (List.tabulate (String.size small + 1 - i, fn d => i + d)))
                          (List.tabulate (String.size small + 1, fn i => i)))
      val () = checkBool "with a dictionary: every split point"
                 (true, List.all
                          (fn ps => ok (feedAll (S.initWithDict {format = S.ZlibFmt, dict = V.dict},
                                                 ps)) = SOME V.t1)
                          (splits V.zlibDict))
      val () = checkBool "empty pieces change nothing"
                 (true, ok (feedAll (S.init {format = S.ZlibFmt},
                                     ["", String.substring (V.zlibL6, 0, 50), "", "",
                                      String.extract (V.zlibL6, 50, NONE), ""])) = SOME V.t1)

      val () = section "InflateStream: states are values"
      val half = String.size V.rawMulti div 2
      val (out1, mid) =
        case S.feed (S.init {format = S.Raw}, String.substring (V.rawMulti, 0, half)) of
            S.Ok x => x
          | S.Err _ => ("", S.init {format = S.Raw})
      val rest = String.extract (V.rawMulti, half, NONE)
      fun finishFrom st = case S.feed (st, rest) of
                              S.Ok (out, st') => if S.isDone st' then SOME (out1 ^ out) else NONE
                            | S.Err _ => NONE
      val () = checkBool "a state can be fed twice" (true, finishFrom mid = SOME V.t2)
      val () = checkBool "the second time gives the same"
                 (true, finishFrom mid = SOME V.t2)
      val () = checkBool "a failed feed leaves the state usable"
                 (true, (case S.feed (mid, "\255\255\255\255\255\255\255\255") of
                             S.Err _ => true | S.Ok _ => false)
                        andalso finishFrom mid = SOME V.t2)
      val () = checkBool "not done in the middle"
                 (true, not (S.isDone mid) andalso S.finish mid = S.Err S.Truncated)
      val () = checkBool "output arrives before the stream ends"
                 (true, String.size out1 > 0 andalso String.isPrefix out1 V.t2)

      val () = section "InflateStream: gzip members"
      val twoMembers = V.gzipCmd1 ^ V.gzipAllFields
      val afterOne =
        case S.feed (S.init {format = S.GzipFmt}, V.gzipCmd1) of
            S.Ok (out, st) => SOME (out, st)
          | S.Err _ => NONE
      val () = checkBool "done after one member"
                 (true, case afterOne of
                            SOME (out, st) => out = V.t1 andalso S.isDone st
                          | NONE => false)
      val () = checkBool "not done inside the next member's header"
                 (true, case afterOne of
                            SOME (_, st) =>
                              (case S.feed (st, String.substring (V.gzipAllFields, 0, 5)) of
                                   S.Ok (out, st') => out = "" andalso not (S.isDone st')
                                 | S.Err _ => false)
                          | NONE => false)
      val () = checkBool "second member decoded, then done"
                 (true, case afterOne of
                            SOME (_, st) =>
                              (case S.feed (st, V.gzipAllFields) of
                                   S.Ok (out, st') => out = V.t1 andalso S.isDone st'
                                 | S.Err _ => false)
                          | NONE => false)
      val () = checkBool "a member may not point back into the one before"
                 (true, case afterOne of
                            SOME (_, st) =>
                              (* header, then a block that starts with a match *)
                              (case S.feed (st, String.substring (V.gzipCmd1, 0, 10)
                                                ^ V.matchAtStart) of
                                   S.Err S.BadDistance => true
                                 | _ => false)
                          | NONE => false)
      val () = checkBool "two members: decode" (true, ok (S.decode {format = S.GzipFmt} twoMembers)
                                                       = SOME (V.t1 ^ V.t1))

      val () = section "InflateStream agrees with the whole-string decoders"
      (* flip one bit of every byte in turn *)
      fun flips s =
        List.tabulate (String.size s, fn i =>
          V.setByte (s, i, Word.toInt (Word.xorb (Word.fromInt (Char.ord (String.sub (s, i))),
                                                  Word.<< (0w1, Word.fromInt (i mod 8))))))
      fun agree (whole, fmt) s = whole s = ok (S.decode {format = fmt} s)
      val () = checkBool "zlib: every one-bit change"
                 (true, List.all (agree (Zlib.inflateZlib, S.ZlibFmt)) (flips V.zlibL6))
      val () = checkBool "gzip: every one-bit change"
                 (true, List.all (agree (Zlib.inflateGzip, S.GzipFmt)) (flips V.gzipAllFields))
      val () = checkBool "raw: every one-bit change, cut in two"
                 (true, List.all
                          (fn s =>
                             let
                               val whole = Inflate.inflateFrom (s, 0)
                               val k = String.size s div 3
                               val parts = feedAll (S.init {format = S.Raw},
                                             [String.substring (s, 0, k), String.extract (s, k, NONE)])
                             in
                               (* the stream also refuses bytes after the end *)
                               case (whole, parts) of
                                   (SOME (out, next), S.Ok out') =>
                                     out = out' andalso next = String.size s
                                 | (SOME (_, next), S.Err S.TrailingData) => next < String.size s
                                 | (NONE, S.Err _) => true
                                 | _ => false
                             end)
                          (flips V.rawFlushed))
      val () = checkBool "most one-bit changes of the zlib stream are caught"
                 (true, List.all (fn s => Zlib.inflateZlib s <> SOME V.t1
                                          orelse s = V.zlibL6) (flips V.zlibL6))

      (* ================= Deflate.compress and the encoder ================= *)
      val () = section "Deflate.compress round trips"
      val levels = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
      fun roundTrips (name, x) =
        checkBool ("levels 0-9: " ^ name)
          (true, List.all (fn l => Inflate.inflate (Deflate.compress {level = l} x) = SOME x)
                          levels)
      val () = List.app roundTrips EncodeTests.corpus
      val () = List.app roundTrips EncodeTests.deepTrees
      val () = roundTrips ("prose", prose)
      val () = roundTrips ("mixed", mixed)
      val () = checkBool "empty input is one empty fixed block"
                 (true, Deflate.compress {level = 6} "" = "\003\000")
      val () = checkBool "level 0, empty input"
                 (true, Deflate.compress {level = 0} "" = "\001\000\000\255\255")
      val () = checkBool "level 0 of abc is one stored block"
                 (true, Deflate.compress {level = 0} "abc" = "\001\003\000\252\255abc")
      val () = checkBool "negative level is level 0"
                 (true, Deflate.compress {level = ~3} "abc" = Deflate.compress {level = 0} "abc")
      val () = checkBool "level above 9 is level 9"
                 (true, Deflate.compress {level = 12} prose = Deflate.compress {level = 9} prose)
      fun everyLength (name, f) =
        checkBool (name ^ ": every length 0..600, levels 1 and 9")
          (true, List.all
                   (fn n =>
                      let val x = lengthInput n in
                        String.size x = n andalso List.all (fn l => f (l, x)) [1, 9]
                      end)
                   (List.tabulate (601, fn n => n)))
      val () = everyLength ("compress", fn (l, x) =>
                 Inflate.inflate (Deflate.compress {level = l} x) = SOME x)
      val () = everyLength ("deflate", fn (l, x) =>
                 Inflate.inflate (Deflate.deflate {level = l} x) = SOME x)
      val () = everyLength ("gzipWith, then InflateStream", fn (l, x) =>
                 case Zlib.gzipWith {level = l, header = Zlib.defaultHeader} x of
                     SOME g => ok (S.decode {format = S.GzipFmt} g) = SOME x
                   | NONE => false)
      (* the same 300 bytes three times, 32768 and then 32769 bytes apart: the
         first repeat is within reach of a match, the second just out of it *)
      val far =
        let val a = randStr (11, 300) in
          String.concat [a, randStr (12, 32768 - 300), a, randStr (13, 32769 - 300), a]
        end
      val () = checkBool "matches 32768 and 32769 bytes back: compress"
                 (true, List.all (fn l => Inflate.inflate (Deflate.compress {level = l} far) = SOME far)
                                 [1, 6, 9])
      val () = checkBool "matches 32768 and 32769 bytes back: deflate"
                 (true, List.all (fn l => Inflate.inflate (Deflate.deflate {level = l} far) = SOME far)
                                 [1, 9])
      (* both repeats within reach, and both out of reach, for comparison *)
      fun spaced (d1, d2) =
        let val a = randStr (11, 300) in
          String.concat [a, randStr (12, d1 - 300), a, randStr (13, d2 - 300), a]
        end
      fun packed x = String.size (Deflate.compress {level = 9} x)
      val () = checkBool "the repeat 32768 back is found, the one 32769 back is not"
                 (true, packed (spaced (32768, 32768)) + 200 < packed far
                        andalso packed far + 200 < packed (spaced (32769, 32769)))

      val () = section "Deflate.compress: levels and blocks"
      fun size l x = String.size (Deflate.compress {level = l} x)
      val () = checkBool "prose: level 1 >= level 6 >= level 9"
                 (true, size 1 prose >= size 6 prose andalso size 6 prose >= size 9 prose)
      val () = checkBool "prose: level 9 is smaller than level 1"
                 (true, size 9 prose < size 1 prose)
      val () = checkBool "prose: lazy matching (level 4) beats greedy with the same search (level 2)"
                 (true, size 4 prose < size 2 prose)
      val () = checkBool "prose: level 9 at most as large as deflate level 9"
                 (true, size 9 prose <= String.size (Deflate.deflate {level = 9} prose))
      val () = checkBool "mixed data: separate blocks beat one block"
                 (true, size 9 mixed < String.size (Deflate.deflate {level = 9} mixed))
      val noise = randStr (21, 100000)
      val () = checkBool "random bytes cost 5 bytes per block, no more"
                 (true, size 6 noise <= 100000 + 5 * 8 andalso size 6 noise > 100000)
      val () = checkBool "level 0: 5 bytes per 65535"
                 (true, size 0 noise = 100000 + 5 * 2)

      val () = section "Deflate.write: output does not depend on the pieces"
      fun sameInPieces (name, l, x, sizes) =
        checkBool (name ^ ", level " ^ Int.toString l)
          (true, chunked (l, x, sizes) = Deflate.compress {level = l} x)
      val () = List.app (fn l => sameInPieces ("prose one byte at a time", l, prose, [1]))
                        [0, 1, 6, 9]
      val () = List.app (fn l => sameInPieces ("prose in pieces of 7, 300, 1, 5000", l, prose,
                                               [7, 300, 1, 5000]))
                        [0, 1, 3, 4, 6, 9]
      val () = List.app (fn l => sameInPieces ("mixed in pieces of 261, 262, 263", l, mixed,
                                               [261, 262, 263]))
                        [1, 6, 9]
      val () = List.app (fn l => sameInPieces ("mixed in pieces of 65535, 3", l, mixed,
                                               [65535, 3]))
                        [0, 2, 9]
      (* long enough to slide the 256 KB window buffer several times *)
      val long = String.concat [text (3, 30000), randStr (31, 150000), repeat (prose, 12),
                                repeat ("z", 200000), text (4, 30000)]
      val longPacked = Deflate.compress {level = 6} long
      val () = checkBool "long input round trip (window slides)"
                 (true, Inflate.inflate longPacked = SOME long)
      val () = checkBool "long input in pieces of 100000 and 37"
                 (true, chunked (6, long, [100000, 37]) = longPacked)
      val () = checkBool "long input, level 1 and level 0"
                 (true, Inflate.inflate (chunked (1, long, [4096])) = SOME long
                        andalso Inflate.inflate (chunked (0, long, [70000])) = SOME long)
      val () = checkBool "long input decoded in pieces of 4096"
                 (true, ok (feedAll (S.init {format = S.Raw}, pieces (longPacked, 4096)))
                        = SOME long)

      val () = section "Deflate.flush"
      (* write each part, flush, and give what came out to a decoder *)
      fun flushRun (level, kind, parts) =
        let
          fun go (e, st, [], acc, good) =
                (good, String.concat (List.rev (Deflate.finish e :: acc)))
            | go (e, st, p :: ps, acc, good) =
                let
                  val (o1, e) = Deflate.write (e, p)
                  val (o2, e) = Deflate.flush (e, kind)
                  val out = o1 ^ o2
                in
                  case S.feed (st, out) of
                      S.Ok (got, st') =>
                        go (e, st', ps, out :: acc,
                            good andalso got = p
                            andalso String.isSuffix "\000\000\255\255" out)
                    | S.Err _ => (false, "")
                end
        in
          go (Deflate.start {level = level}, S.init {format = S.Raw}, parts, [], true)
        end
      val parts = pieces (prose, 3000)
      val () = List.app
                 (fn l =>
                    let val (good, all) = flushRun (l, Deflate.SyncFlush, parts) in
                      checkBool ("sync flush, level " ^ Int.toString l
                                 ^ ": each part decodable as soon as flushed")
                        (true, good);
                      checkBool ("sync flush, level " ^ Int.toString l ^ ": whole stream")
                        (true, Inflate.inflate all = SOME prose)
                    end)
                 [0, 1, 6, 9]
      val () = checkBool "full flush: each part decodable as soon as flushed"
                 (true, #1 (flushRun (6, Deflate.FullFlush, parts)))
      val (headPart, tailPart) = (String.substring (prose, 0, 10000), String.extract (prose, 10000, NONE))
      fun cutStream kind =
        let
          val e = Deflate.start {level = 9}
          val (a, e) = Deflate.write (e, headPart)
          val (b, e) = Deflate.flush (e, kind)
          val (c, e) = Deflate.write (e, tailPart)
          val d = Deflate.finish e
        in
          (a ^ b, c ^ d)
        end
      val (fullHead, fullTail) = cutStream Deflate.FullFlush
      val (syncHead, syncTail) = cutStream Deflate.SyncFlush
      val () = checkBool "full flush: what follows is a stream of its own"
                 (true, Inflate.inflate fullTail = SOME tailPart)
      val () = checkBool "sync flush: what follows still points back"
                 (true, Inflate.inflate syncTail <> SOME tailPart
                        andalso Inflate.inflate (syncHead ^ syncTail) = SOME prose)
      val () = checkBool "sync flush keeps the window, so it costs less"
                 (true, String.size (syncHead ^ syncTail) < String.size (fullHead ^ fullTail))
      val () = checkBool "flush of an empty encoder is the marker alone"
                 (true, #1 (Deflate.flush (Deflate.start {level = 6}, Deflate.SyncFlush))
                        = "\000\000\000\255\255")
      val () = checkBool "flush, then finish with no input"
                 (true, let val (a, e) = Deflate.flush (Deflate.start {level = 6}, Deflate.SyncFlush)
                        in Inflate.inflate (a ^ Deflate.finish e) = SOME "" end)
      val () = checkRaises "write after finish raises"
                 (fn () => let val e = Deflate.start {level = 6}
                               val _ = Deflate.finish e
                           in Deflate.write (e, "x") end)
      val () = checkRaises "finish twice raises"
                 (fn () => let val e = Deflate.start {level = 6}
                               val _ = Deflate.finish e
                           in Deflate.finish e end)

      (* ================= preset dictionaries ================= *)
      val () = section "preset dictionaries"
      val dict = text (9, 400)
      val record = String.substring (dict, 300, 700) ^ "and a new ending"
      fun withDict l = Deflate.deflateWithDict {level = l, dict = dict} record
      val () = checkBool "round trip at levels 0-9"
                 (true, List.all (fn l => Inflate.inflateWithDict {dict = dict} (withDict l)
                                          = SOME record) levels)
      val () = checkBool "a dictionary that resembles the input saves space"
                 (true, String.size (withDict 9) * 2 < String.size (Deflate.compress {level = 9} record))
      val () = checkBool "without the dictionary the stream does not decode to the input"
                 (true, Inflate.inflate (withDict 9) <> SOME record)
      val () = checkBool "empty dictionary is compress"
                 (true, Deflate.deflateWithDict {level = 6, dict = ""} prose
                        = Deflate.compress {level = 6} prose)
      val bigDict = randStr (41, 40000)
      val tailCopy = String.extract (bigDict, 39000, NONE) ^ String.substring (bigDict, 0, 500)
      val () = checkBool "dictionary above 32768 bytes: only its end is used"
                 (true, let val c = Deflate.deflateWithDict {level = 9, dict = bigDict} tailCopy in
                          Inflate.inflateWithDict {dict = bigDict} c = SOME tailCopy
                          andalso Inflate.inflateWithDict
                                    {dict = String.extract (bigDict, 40000 - 32768, NONE)} c
                                  = SOME tailCopy
                          (* the 1000 bytes from the end are matched, the first 500 are not *)
                          andalso String.size c < 600 andalso String.size c > 500
                        end)
      val () = checkBool "startWithDict in pieces equals deflateWithDict"
                 (true, let
                          val e = Deflate.startWithDict {level = 6, dict = dict}
                          val (a, e) = Deflate.write (e, String.substring (record, 0, 100))
                          val (b, e) = Deflate.write (e, String.extract (record, 100, NONE))
                        in
                          a ^ b ^ Deflate.finish e = withDict 6
                        end)
      val zd = Zlib.deflateZlibWithDict {level = 9, dict = dict} record
      val () = checkBool "zlib: round trip"
                 (true, Zlib.inflateZlibWithDict {dict = dict} zd = SOME record)
      val () = checkBool "zlib: FDICT set, DICTID is the dictionary's Adler-32"
                 (true, (Char.ord (String.sub (zd, 1)) div 32) mod 2 = 1
                        andalso (Char.ord (String.sub (zd, 0)) * 256 + Char.ord (String.sub (zd, 1))) mod 31 = 0
                        andalso String.substring (zd, 2, 4)
                                = String.implode (List.map (fn sh =>
                                    Char.chr (Word32.toInt (Word32.andb
                                      (Word32.>> (Zlib.adler32 dict, sh), 0wxFF))))
                                    [0w24, 0w16, 0w8, 0w0]))
      val () = checkBool "zlib: plain inflateZlib and a wrong dictionary give NONE"
                 (true, Zlib.inflateZlib zd = NONE
                        andalso Zlib.inflateZlibWithDict {dict = record} zd = NONE
                        andalso Zlib.inflateZlibWithDict {dict = ""} zd = NONE)
      val () = checkBool "zlib: stream decoder, every split point"
                 (true, List.all
                          (fn ps => ok (feedAll (S.initWithDict {format = S.ZlibFmt, dict = dict}, ps))
                                    = SOME record)
                          (splits zd))
      val () = checkBool "zlib: every length 0..300 with a dictionary"
                 (true, List.all
                          (fn n =>
                             let val x = text (n, n div 3) in
                               Zlib.inflateZlibWithDict {dict = dict}
                                 (Zlib.deflateZlibWithDict {level = 6, dict = dict} x) = SOME x
                             end)
                          (List.tabulate (301, fn n => n)))

      (* ================= gzip headers ================= *)
      val () = section "gzip headers as data"
      val full = { text = true, mtime = 0wx5E0BE100 : Word32.word, xfl = 2, os = 3,
                   extra = SOME "Xx\002\000ok", name = SOME "notes.txt",
                   comment = SOME "written by the tests", hcrc = true }
      val packed = Zlib.gzipWith {level = 9, header = full} prose
      val () = checkBool "gzipWith, gunzipMembers: header and data come back"
                 (true, Option.mapPartial Zlib.gunzipMembers packed = SOME [(full, prose)])
      val () = checkBool "gzipWith output is an ordinary gzip file"
                 (true, Option.mapPartial Zlib.inflateGzip packed = SOME prose)
      val plain = Zlib.gzipWith {level = 6, header = Zlib.defaultHeader} V.msg
      val () = checkBool "defaultHeader: the ten fixed bytes"
                 (true, Option.map (fn g => String.substring (g, 0, 10)) plain
                        = SOME "\031\139\008\000\000\000\000\000\000\255")
      val () = checkBool "defaultHeader round trip"
                 (true, Option.mapPartial Zlib.gunzipMembers plain
                        = SOME [(Zlib.defaultHeader, V.msg)])
      val () = checkBool "gzip writes defaultHeader but for XFL"
                 (true, Zlib.gunzipMembers (Zlib.gzip {level = 6} V.msg)
                        = SOME [(Zlib.defaultHeader, V.msg)])
      fun each (name, h) =
        checkBool ("one field: " ^ name)
          (true, Option.mapPartial Zlib.gunzipMembers (Zlib.gzipWith {level = 1, header = h} "data")
                 = SOME [(h, "data")])
      val d = Zlib.defaultHeader
      fun upd {text, mtime, xfl, os, extra, name, comment, hcrc} = 
        {text = text, mtime = mtime, xfl = xfl, os = os, extra = extra, name = name,
         comment = comment, hcrc = hcrc} : Zlib.gzHeader
      val () = each ("name", upd {text = false, mtime = 0w0, xfl = 0, os = 255, extra = NONE,
                                  name = SOME "a.txt", comment = NONE, hcrc = false})
      val () = each ("comment", upd {text = false, mtime = 0w0, xfl = 0, os = 255, extra = NONE,
                                     name = NONE, comment = SOME "c", hcrc = false})
      val () = each ("extra", upd {text = false, mtime = 0w0, xfl = 0, os = 255,
                                   extra = SOME (randStr (51, 65535)),
                                   name = NONE, comment = NONE, hcrc = false})
      val () = each ("empty extra, name and comment",
                     upd {text = false, mtime = 0w0, xfl = 0, os = 255, extra = SOME "",
                          name = SOME "", comment = SOME "", hcrc = false})
      val () = each ("header CRC alone", upd {text = false, mtime = 0w0, xfl = 0, os = 255,
                                              extra = NONE, name = NONE, comment = NONE, hcrc = true})
      val () = each ("text, time, XFL, OS", upd {text = true, mtime = 0wxFFFFFFFF, xfl = 4, os = 0,
                                                 extra = NONE, name = NONE, comment = NONE,
                                                 hcrc = false})
      fun refused (name, h) =
        checkBool ("refused: " ^ name)
          (true, Zlib.gzipWith {level = 6, header = h} "data" = NONE)
      val () = refused ("zero byte in name",
                        upd {text = false, mtime = 0w0, xfl = 0, os = 255, extra = NONE,
                             name = SOME "a\000b", comment = NONE, hcrc = false})
      val () = refused ("zero byte in comment",
                        upd {text = false, mtime = 0w0, xfl = 0, os = 255, extra = NONE,
                             name = NONE, comment = SOME "\000", hcrc = false})
      val () = refused ("extra of 65536 bytes",
                        upd {text = false, mtime = 0w0, xfl = 0, os = 255,
                             extra = SOME (randStr (52, 65536)),
                             name = NONE, comment = NONE, hcrc = false})
      val () = refused ("XFL 256", upd {text = false, mtime = 0w0, xfl = 256, os = 255,
                                        extra = NONE, name = NONE, comment = NONE, hcrc = false})
      val () = refused ("OS -1", upd {text = false, mtime = 0w0, xfl = 0, os = ~1,
                                      extra = NONE, name = NONE, comment = NONE, hcrc = false})
      val () = checkBool "members of a file made of three"
                 (true, case (packed, plain) of
                            (SOME a, SOME b) =>
                              Zlib.gunzipMembers (a ^ Zlib.gzip {level = 6} "middle" ^ b)
                              = SOME [(full, prose), (d, "middle"), (d, V.msg)]
                          | _ => false)
      val () = checkBool "gunzipMembers of nothing, and of a broken file"
                 (true, Zlib.gunzipMembers "" = NONE
                        andalso Zlib.gunzipMembers (V.gzipCmd1 ^ "x") = NONE
                        andalso Zlib.gunzipMembers (String.substring (V.gzipCmd1, 0, 30)) = NONE)
      val () = checkBool "stream decoder reads gzipWith output, one byte at a time"
                 (true, case packed of
                            SOME g => ok (feedAll (S.init {format = S.GzipFmt}, pieces (g, 1)))
                                      = SOME prose
                          | NONE => false)
    in
      ()
    end
end
