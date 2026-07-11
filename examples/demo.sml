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
