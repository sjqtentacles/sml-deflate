(* demo.sml - DEFLATE/zlib/gzip round-trip over a repetitive text sample:
   compress at several levels, inflate back, wrap in zlib/gzip containers,
   and checksum with Adler-32. Deterministic: identical output on every run
   and both compilers. *)

structure D = Deflate
structure I = Inflate
structure Z = Zlib

val sample =
  String.concat (List.tabulate (8, fn _ =>
    "the quick brown fox jumps over the lazy dog. "))

val () = print ("Sample text: " ^ Int.toString (String.size sample) ^ " bytes\n")

val () = print "\nRaw DEFLATE (RFC 1951):\n"
val () =
  List.app
    (fn level =>
       let
         val compressed = D.deflate {level = level} sample
       in
         print ("  level " ^ Int.toString level ^ ": "
                ^ Int.toString (String.size compressed) ^ " bytes\n")
       end)
    [0, 1, 6, 9]

val raw9 = D.deflate {level = 9} sample
val recovered = valOf (I.inflate raw9)
val () = print ("  round-trip (level 9) matches original: "
                ^ Bool.toString (recovered = sample) ^ "\n")

val () = print "\nzlib container (RFC 1950):\n"
val zbytes = Z.deflateZlib {level = 6} sample
val () = print ("  deflateZlib level 6: " ^ Int.toString (String.size zbytes) ^ " bytes\n")
val zrecovered = valOf (Z.inflateZlib zbytes)
val () = print ("  round-trip matches original: "
                ^ Bool.toString (zrecovered = sample) ^ "\n")

val () = print "\ngzip container (RFC 1952):\n"
val gzbytes = Z.gzip {level = 6} sample
val () = print ("  gzip level 6: " ^ Int.toString (String.size gzbytes) ^ " bytes\n")
val gzrecovered = valOf (Z.inflateGzip gzbytes)
val () = print ("  round-trip matches original: "
                ^ Bool.toString (gzrecovered = sample) ^ "\n")

val () = print ("\nAdler-32 checksum of sample: "
                ^ Word32.toString (Z.adler32 sample) ^ "\n")

(* ----- the streaming encoder: Deflate.compress and start/write/finish ----- *)
structure S = InflateStream

(* prose-like text that does not simply repeat, so the levels have work to do *)
val words = Vector.fromList
  ["the ", "window ", "slides ", "over ", "bytes; ", "a ", "match ", "points ",
   "back ", "and ", "saves ", "space.\n", "Huffman ", "codes ", "follow ", "counts "]
val essay =
  let
    val st = ref (0w2024 : Word32.word)
    fun next () =
      ( st := Word32.+ (Word32.* (!st, 0w1103515245), 0w12345)
      ; Word32.toInt (Word32.andb (Word32.>> (!st, 0w16), 0wx7FFF)) )
    fun word () = let val r = next () mod 16 in Vector.sub (words, (r * r) div 16) end
  in
    String.concat (List.tabulate (4000, fn _ => word ()))
  end

val () = print ("\nDeflate.compress (blocks of their own, lazy matching), "
                ^ Int.toString (String.size essay) ^ " bytes of text:\n")
val () =
  List.app
    (fn level =>
       print ("  level " ^ Int.toString level ^ ": "
              ^ Int.toString (String.size (D.compress {level = level} essay))
              ^ " bytes\n"))
    [1, 4, 6, 9]

(* The same stream, written in pieces. *)
fun inPieces (s, k) =
  let
    fun go (off, e, acc) =
      if off >= String.size s then String.concat (List.rev (D.finish e :: acc))
      else
        let
          val n = Int.min (k, String.size s - off)
          val (out, e) = D.write (e, String.substring (s, off, n))
        in
          go (off + n, e, out :: acc)
        end
  in
    go (0, D.start {level = 6}, [])
  end
val () = print ("  written 1000 bytes at a time, same output: "
                ^ Bool.toString (inPieces (essay, 1000) = D.compress {level = 6} essay) ^ "\n")

(* A sync flush makes everything written so far decodable. *)
val () = print "\nSync flush (Deflate.flush):\n"
val enc = D.start {level = 6}
val (part1, enc) = D.write (enc, "first message; ")
val (mark1, enc) = D.flush (enc, D.SyncFlush)
val sent = part1 ^ mark1
val () = print ("  " ^ Int.toString (String.size sent) ^ " bytes sent, ending in 00 00 FF FF: "
                ^ Bool.toString (String.isSuffix "\000\000\255\255" sent) ^ "\n")
val dec = S.init {format = S.Raw}
val () =
  case S.feed (dec, sent) of
      S.Ok (text, _) => print ("  the receiver already has: \"" ^ text ^ "\"\n")
    | S.Err e => print ("  error: " ^ S.errorToString e ^ "\n")

(* ----- decoding in pieces, with a reason when it fails ----- *)
val () = print "\nInflateStream (gzip, 16 bytes at a time):\n"
fun feedPieces (st, s, k) =
  let
    fun go (st, off, acc) =
      if off >= String.size s
      then (case S.finish st of
                S.Ok () => S.Ok (String.concat (List.rev acc))
              | S.Err e => S.Err e)
      else
        case S.feed (st, String.substring (s, off, Int.min (k, String.size s - off))) of
            S.Ok (out, st') => go (st', off + k, out :: acc)
          | S.Err e => S.Err e
  in
    go (st, 0, [])
  end
fun report (label, r) =
  print ("  " ^ label ^ ": "
         ^ (case r of
                S.Ok out => "ok, " ^ Int.toString (String.size out) ^ " bytes"
              | S.Err e => "error: " ^ S.errorToString e) ^ "\n")
val () = report ("whole file", feedPieces (S.init {format = S.GzipFmt}, gzbytes, 16))
val () = report ("two members", feedPieces (S.init {format = S.GzipFmt}, gzbytes ^ gzbytes, 16))
val () = report ("cut short",
                 feedPieces (S.init {format = S.GzipFmt},
                             String.substring (gzbytes, 0, String.size gzbytes - 5), 16))
val damaged =
  String.substring (gzbytes, 0, String.size gzbytes - 8) ^ "\000"
  ^ String.extract (gzbytes, String.size gzbytes - 7, NONE)
val () = report ("damaged CRC", feedPieces (S.init {format = S.GzipFmt}, damaged, 16))
(* a wrong first byte is a bad header at once, not a wait for more input *)
val () = report ("a zip file, first 2 bytes",
                 case S.feed (S.init {format = S.GzipFmt}, "PK") of
                     S.Ok _ => S.Ok ""
                   | S.Err e => S.Err e)
(* input that is not trusted: bound the output *)
val () = report ("limit of 1000 bytes", S.decodeMax {format = S.GzipFmt, maxOutput = 1000} gzbytes)
val () = report ("limit of 100 bytes", S.decodeMax {format = S.GzipFmt, maxOutput = 100} gzbytes)

(* ----- gzip header fields ----- *)
val () = print "\ngzip header as data (Zlib.gzipWith, Zlib.gunzipMembers):\n"
val header : Z.gzHeader =
  { text = true, mtime = 0w1577836800, xfl = 0, os = 255, extra = NONE,
    name = SOME "fox.txt", comment = SOME "demo", hcrc = true }
val named = valOf (Z.gzipWith {level = 9, header = header} sample)
val () =
  case Z.gunzipMembers (named ^ gzbytes) of
      SOME members =>
        List.app
          (fn (h : Z.gzHeader, data) =>
             print ("  member: name " ^ (case #name h of SOME n => n | NONE => "(none)")
                    ^ ", mtime " ^ LargeInt.toString (Word32.toLargeInt (#mtime h))
                    ^ ", " ^ Int.toString (String.size data) ^ " bytes\n"))
          members
    | NONE => print "  not a gzip file\n"

(* ----- preset dictionary ----- *)
val () = print "\nPreset dictionary (RFC 1950 2.2):\n"
val dict = "{\"user\": \"\", \"action\": \"\", \"status\": \"ok\", \"items\": []}"
val record = "{\"user\": \"ada\", \"action\": \"login\", \"status\": \"ok\", \"items\": [1, 2]}"
val plainZ = Z.deflateZlib {level = 9} record
val dictZ = Z.deflateZlibWithDict {level = 9, dict = dict} record
val () = print ("  record: " ^ Int.toString (String.size record) ^ " bytes; zlib: "
                ^ Int.toString (String.size plainZ) ^ " bytes; zlib with dictionary: "
                ^ Int.toString (String.size dictZ) ^ " bytes\n")
val () = print ("  decoded with the dictionary: "
                ^ Bool.toString (Z.inflateZlibWithDict {dict = dict} dictZ = SOME record) ^ "\n")
val () = print ("  without it: "
                ^ (case S.decode {format = S.ZlibFmt} dictZ of
                       S.Ok _ => "ok"
                     | S.Err e => S.errorToString e) ^ "\n")
