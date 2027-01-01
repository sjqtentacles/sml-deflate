(* review.sml

   Regression tests for the findings of the independent review of the
   streaming decoder and the new encoder:

     - the streaming decoder's output limits and its promise that no
       exception escapes;
     - the cost of feeding small pieces;
     - which error a short or early bad header gives;
     - encoder output pinned byte for byte, each string checked outside this
       library.

   The pinned encoder outputs below were written by this library
   (Deflate.compress, the streaming encoder with flushes, the dictionary
   functions, Zlib.gzipWith) and then decoded by zlib 1.2.12 (through Python
   3: zlib.decompressobj with wbits -15, 15 and 31 and zdict, and
   gzip.decompress) back to the original input, [VectorTests.t1] or [t2]. The
   tests check that the encoder still writes exactly these bytes and that
   this library's decoders read them, so the encoder cannot drift together
   with the decoder unnoticed. If the encoder is changed on purpose, these
   bytes change: decode the new ones with zlib before pinning them. *)

structure ReviewTests =
struct
  open Harness
  structure S = InflateStream
  structure V = VectorTests

  fun hex parts =
    let
      val s = String.concat parts
      fun digit c = if Char.isDigit c then Char.ord c - 48 else Char.ord c - 55
    in
      CharVector.tabulate (String.size s div 2, fn i =>
        Char.chr (digit (String.sub (s, 2 * i)) * 16 + digit (String.sub (s, 2 * i + 1))))
    end

  (* ---- encoder outputs verified with zlib (see the header) ---- *)
  val compress_t1_L1 =   (* 151 bytes *)
    hex [ "7D535B0EC2300CFBDF2972843A4DD3F63CA80824C4101BF747E21BFBDBB2FC88"
        , "F3B83F9715DBAF76DE969DEB38EDB2BF5F9F63FB21A0485064520449216F14AA"
        , "9C155C2BB9C1C153A1882E5CF082CB21B94B4C1ECE4527DE046F70BDEADC674D"
        , "9E2F442F118237B85E73EEB3759E2F452F29785DE875E173887C53F432459F28"
        , "E21028E28280383DD466E0626CA86AA5A1E6DDFEFFC517"
        ]
  val compress_t1_L6 =   (* 151 bytes *)
    hex [ "7D934B0E02310C43F7738A1EA149D3DF795011488841CC707F24D6F8AD2DD78E"
        , "ED3EEECF9572DAAFE9BCAD74AEE34C97FDFDFA1CDB0F31898444A67EAD49C8AB"
        , "848A6685D66ADAE0D05759862C1C78A1E5AC41221322814CBC026F68BDE2DA67"
        , "69D036E41201BCA1F5AA6B9FB5EBFB1AE4D280D741AF83CF01F74DC865429E96"
        , "A108CBD0A019546FB41973189B155A69D0BCEBFF7FF105"
        ]
  val compress_t1_L9 =   (* 149 bytes *)
    hex [ "7D934B0E02310C43F7738A1EA149D3DF795011488841CC707F24D6F8AD2DD7F1"
        , "A78FFB73A59CF66B3A6F2B9DEB38D3657FBF3EC7F6434C222191A95F6B12F22A"
        , "A1A259A1B59A3E70685796210B075E04B88644264402997805DED07AC5037286"
        , "B6219708E00DAD575DDF59BBF6D7209706BC0E7A1DEE1CE06F422EB3D1CEA008"
        , "CBD0A019546FB41973189B155A69D0BCEBFF7FF105"
        ]
  val compress_t2_L1 =   (* 495 bytes *)
    hex [ "75D54D8A1B410C86E17D4E510708A1F52F91D338333D1E83E981C41072FB7869"
        , "B5A48D1645F16D9EC5BBADEBEF7D3FD6AFAFC7E3BEFFF9BE02627D5E8EEBEDB8"
        , "AEAF633D3EF7F5F772BFFF5C4EBE2E6F6FB7F7FD783C1FFEAD8FE7FDF1CDC4D6"
        , "E5785FB78FE7F77DA9E9795142FA4501EE1699E8759104CF8B68D02F426CDD22"
        , "6CF1BA887E1E0CB67ED055BB4173791DB48DCF8B8AD42F0A63B7C80AAF8BE405"
        , "06638041686180128C1497B0C1C5A37571482E46C5456570116B5DD8930B6F05"
        , "867080416E6140138C17974125B055714E2AA645456D5091685504920A536121"
        , "1958D05A1688C402505868500969555C938A7951B16D50516C5584930A6B65F1"
        , "0186B6160631C1001718195CC25A178FE4E2505C8C061795D6452CB970141786"
        , "0186A885414E30A005C627976E2E30A9381715D34145BD55D12DA9081615A681"
        , "85A465414B2C1085056060A1562524A9B815158B41C5A055514C2AC245857560"
        , "216F61684B308805067882695DC2934B6CC5C5A7EA5B5F7DCDD5975A7D9EAACF"
        , "7DF529571F6BF561AA7E1FFDA412B5F93E35DFFAE66B6EBED6E6CBD47CEE9B4F"
        , "B9F9589B0F53F3A16F7E4E7ED4E6FBD47CEB9B6FB9F95A9B2F53F3B96F3EE5E6"
        , "536D3E4ECD87BEF939F9519B1FDBE0E27DF52D575F6BF565AA3EF7D5E75C7DAA"
        , "D5C7A9FAD057FF14FDC21253F4FF03"
        ]
  val compress_t2_L4 =   (* 495 bytes *)
    hex [ "75D54D8A1B410C86E17D4E510708A1F52F91D338333D1E83E981C41072FB7869"
        , "B5A44D2D8AE283E6A179B775FDBDEFC7FAF5F578DCF73FDF5740ACCFCB71BD1D"
        , "D7F575ACC7E7BEFE5EEEF79FCBC9D7E5EDEDF6BE1F8FE7C5BFF5F13C7F7C33B1"
        , "7539DED7EDE3F97C5F6A7A5E94907E5180BB45267A5D24C1F3221AF48B105BB7"
        , "085BBC2EA29F0783AD1F74D56ED05C5E076DE3F3A222F58BC2D82DB242FA682F"
        , "3018030C420B039460A4B8840D2E1EAD8B4372312A2E2A838B58EBC29E5C782B"
        , "3084030C720B039A60BCB80C2A81AD8A7352312D2A6A838A44AB229054980A0B"
        , "C9C082D6B240241680C242834A48ABE29A54CC8B8A6D838A62AB229C54582B8B"
        , "0F30B4B530880906B8C0C8E012D6BA78241787E26234B8A8B42E62C985A3B830"
        , "0C30442D0C7282012D303EB9747381A77FA5A8980E2AEAAD8A6E4945B0A8300D"
        , "2C242D0B5A6281282C00030BB52A2149C5ADA8580C2A06AD8A6252112E2AAC03"
        , "0B790B435B82412C30C0134CEB129E5C622B2E3E55DFFAEA6BAEBED4EAF3547D"
        , "EEAB4FB9FA58AB0F53F5FBE82795A8CDF7A9F9D6375F73F3B5365FA6E673DF7C"
        , "CACDC7DA7C989A0F7DF373F2A336DFA7E65BDF7CCBCDD7DA7C999ACF7DF32937"
        , "9F6AF3716A3EF4CDCFC98FDAFCD80617EFAB6FB9FA5AAB2F53F5B9AF3EE7EA53"
        , "AD3E4ED587BEFAA7E8179698A2FF1F"
        ]
  val compress_t2_L6 =   (* 493 bytes *)
    hex [ "75D54F8ADB700C86E17D4FF13B4029D67F899E269DF16402C1036DA0F4F6CD32"
        , "B2A48D17C67C201ECCBBADEBEF7D3FD6AFAFC7E3BEFFF9BE02627D5E8EEBEDB8"
        , "AEAF633D3EF7F5F772BFFF5C4EBE2E6F6FB7F7FD783C5FFC5B1FCFE78F6F26B6"
        , "2EC7FBBA7D3C3FDF979A9E1725A45F14E06E91895E1749F0BC8806FD22C4D62D"
        , "C216AF8BE8E568B6E168D5F66897D741DBF8BCA848C3D18CEDD10AE9682F3018"
        , "030C420B039460A4B8840D2E1EAD8B4372312A2E2A838B58EBC29E5C782B3084"
        , "030C720B039A60BCB80C2A81AD8A7352312D2A6A838A44AB229054980A0BC9C0"
        , "82D6B240241680C242834A48ABE29A54CC8B8A6D838A62AB229C54582B8B0F30"
        , "B4B530880906B8C0C8E012D6BA78241787E26234B8A8B42E62C985A3B8300C30"
        , "442D0C7282012D303EB9747381A77FA5A8980E2AEAAD8A6E4945B0A8300D2C24"
        , "2D0B5A6281282C00030BB52A2149C5ADA8580C2A06AD8A6252112E2AAC030B79"
        , "0B435B82412C30C0134CEB129E5C622B2E3E55DFFAEA6BAEBED4EAF3547DEEAB"
        , "4FB9FA58AB0F53F5FBE82795A8CDF7A9F9D6375F73F3B5365FA6E673DF7CCACD"
        , "C7DA7C989A0F7DF373F2A336DFA7E65BDF7CCBCDD7DA7C999ACF7DF329379F6A"
        , "F3716A3EF4CDCFC98FDAFCD80617EFAB6FB9FA5AAB2F53F5B9AF3EE7EA53AD3E"
        , "4ED587BEFAA7E8179698A2FF1F"
        ]
  val compress_t2_L9 =   (* 494 bytes *)
    hex [ "75D54D8A1B510C46D17956F11610C2D3BF4456E37457BB0DC60D892164F7F1D0"
        , "B2A4490D8AE20371B0EF5EE7DFC7715BBFBEEEF7EBF1E7FB0A88F579BA9D2FB7"
        , "F3FABAADFBE7B1FE9EAED79FCBC9D7E9EDEDF27EDCEE8F17FFD6C7E3F9E39B89"
        , "ADD3ED7D5D3E1E9F1F4B4D5F1725A45F14E06E91899E1749F075110DFA4588DD"
        , "2DC28EE745F47234DB70B46A7BB4CBF3A06D7E5D54A4E168C6F6688574B41718"
        , "8C0106A185014A30525CC206178FD6C521B918151795C145AC75614F2EBC0B0C"
        , "E10083DCC28026182F2E834A60ABE29C544C8B8ADAA022D1AA082415A6C24232"
        , "B0A0B52C108905A0B0D0A012D2AAB82615F3A2627B50516C5584930A6B65F101"
        , "86760B8398608077FDD7198EB6D6C523B9381417A3C145A575114B2E1CC58561"
        , "80216A6190130C6881F1C9A59B0B7CF9AD1415D34145BD55D19D54048B0AD3C0"
        , "42D2B2A0251688C20230B050AB129254DC8A8AC5A062D0AA282615E1A2C23AB0"
        , "90B730B4130C6281019E605A97F0E412BBB8F8547DEBABAFB9FA52ABCF53F5B9"
        , "AF3EE5EA63AD3E4CD5EFA39F54A236DFA7E65BDF7CCDCDD7DA7C999ACF7DF329"
        , "371F6BF3616A3EF4CDCFC98FDA7C9F9A6F7DF32D375F6BF3656A3EF7CDA7DC7C"
        , "AACDC7A9F9D0373F273F6AF3630F2EDE57DF72F5B5565FA6EA735F7DCED5A75A"
        , "7D9CAA0F7DF55FA25F58628AFE7F"
        ]
  val stream_flush_t1_L6 =   (* 219 bytes *)
    hex [ "CAC9CC4B553050C84F5328C9485528492D2E5148CE2F2A282DE602CB18E29431"
        , "C1296389DB34339C5246A638A58C71EB32C16D97196E075AE0F695A1019EB000"
        , "000000FFFF7C91C111C03008C3668A3184ECBF585F7D5A03E864848073D69D81"
        , "220F92401335709B7DA5BCB306BE0D5D6CE036FB5A7967DF7CDFFC5D3E000000"
        , "FFFF7DCF510E80200C03D07F4FB1236C730C388FC16862C408DEDF0B50BE5F9A"
        , "B6857A699DB6FA3E5F5BAEF32EE4D1A9EED48F8145CDD892414B26D0323336C7"
        , "3961C585C2092F1509F8A2A88609E64972F549A7D9646DD0E1CF1F"
        ]
  val dict_raw_t1_L9 =   (* 120 bytes *)
    hex [ "7D93511200210842AF14A666F7BFD8CEF4BDBC6F2404E94DACBF9987C8226991"
        , "EB5F6B0B4559687B567AADF60B8E77A5055904F032C13524722112C8240A78E3"
        , "F57624E40CD7865C3281375EAFC2EF59C7FB6BC8A5817740EFC09E03FE2EE472"
        , "9B7A0687D0820B4A707A51671450366D6A6952BDEBFF5F7C"
        ]
  val dict_zlib_t1_L6 =   (* 132 bytes *)
    hex [ "78BBCE430AB27D93511200210842AF24A656F7BFD8CEF4BDBC6F2410EC4DC4DF"
        , "CC436491B2C8F5AF8D85B22DB43CABBCD67883C76FA5802C1278E5E53490C885"
        , "4820936CE01DAFB7D2FB5C036D432E55C03B5EAFD3FBECEDF71BC86580B7416F"
        , "83CF03FB5DC8E5429E0A2842010D4A50BDE86694706C5A74A545E7DDFFFFE203"
        , "94E575D4"
        ]
  val stream_dict_flush_t1_L4 =   (* 141 bytes *)
    hex [ "02AB30C0A6062C638853C604A78C254E1943339C5246A638A58C71EB32C16D97"
        , "196E075AE0F695A1019EB000000000FFFF7D930B1500310CC22C8D7E37FFC6CE"
        , "C011013C20A501BAF2761A9F52CF970B60120DBAEBFD327CCE1CDFAF804B15E8"
        , "AEF7EBF0397B7DBF012E03BA05BF859C17FA3DE0F280A70E1C42072E28C1E945"
        , "9B51C0D894B4D2A279F7FF5F7C"
        ]
  val gzipWith_t1_L6 =   (* 197 bytes *)
    hex [ "1F8B081F00F1536500030600616202007879636F727075732E7478740070696E"
        , "6E6564005E8D7D934B0E02310C43F7738A1EA149D3DF795011488841CC707F24"
        , "D6F8AD2DD78EED3EEECF9572DAAFE9BCAD74AEE34C97FDFDFA1CDB0F31898444"
        , "A67EAD49C8AB848A6685D66ADAE0D05759862C1C78A1E5AC41221322814CBC02"
        , "6F68BDE2DA6769D036E41201BCA1F5AA6B9FB5EBFB1AE4D280D741AF83CF01F7"
        , "4DC865429E96A108CBD0A019546FB41973189B155A69D0BCEBFF7FF105D74778"
        , "1D5A040000"
        ]

  val flushCut1 = 69     (* bytes up to and including the sync flush *)
  val flushIn1 = 300     (* input bytes before it *)
  val flushCut2 = 130    (* bytes up to and including the full flush *)
  val flushIn2 = 700

  val pinnedHeader : Zlib.gzHeader =
    { text = true, mtime = 0w1700000000, xfl = 0, os = 3,
      extra = SOME "ab\002\000xy", name = SOME "corpus.txt",
      comment = SOME "pinned", hcrc = true }
  (* 10 fixed bytes, XLEN and 6, 11 of name, 7 of comment; then the CRC16 *)
  val pinnedHcrcAt = 36

  (* ---- helpers ---- *)
  val t1 = V.t1 and t2 = V.t2 and dict = V.dict
  val randStr = EncodeTests.randStr
  fun ok (S.Ok x) = SOME x
    | ok (S.Err _) = NONE
  fun err (S.Ok _) = NONE
    | err (S.Err e) = SOME e
  fun upTo n = List.tabulate (n + 1, fn i => i)
  (* [s] in pieces of [k] bytes *)
  fun pieces (s, k) =
    let val n = String.size s in
      List.tabulate ((n + k - 1) div k, fn i =>
        String.substring (s, i * k, Int.min (k, n - i * k)))
    end

  (* Feed the pieces with [feedFn]; the output up to the end or the first
     error, and how it ended. *)
  fun drive feedFn (st, ps) =
    let
      fun go (st, [], acc) = (String.concat (List.rev acc), S.finish st)
        | go (st, p :: rest, acc) =
            (case feedFn (st, p) of
                 S.Ok (out, st') => go (st', rest, out :: acc)
               | S.Err e => (String.concat (List.rev acc), S.Err e))
    in
      go (st, ps, [])
    end

  fun run () =
    let
      (* ============ encoder output against zlib ============ *)
      val () = section "encoder output, pinned and verified with zlib"
      fun rawBack x s = Inflate.inflate s = SOME x
                        andalso ok (S.decode {format = S.Raw} s) = SOME x
      fun pin (name, want, got, back) =
        ( checkBool (name ^ ": the bytes zlib decoded") (true, got = want)
        ; checkBool (name ^ ": read back by this library") (true, back want) )
      val () = List.app
                 (fn (l, want) =>
                    pin ("compress level " ^ Int.toString l ^ " of t1", want,
                         Deflate.compress {level = l} t1, rawBack t1))
                 [(1, compress_t1_L1), (6, compress_t1_L6), (9, compress_t1_L9)]
      val () = List.app
                 (fn (l, want) =>
                    pin ("compress level " ^ Int.toString l ^ " of t2", want,
                         Deflate.compress {level = l} t2, rawBack t2))
                 [(1, compress_t2_L1), (4, compress_t2_L4), (6, compress_t2_L6),
                  (9, compress_t2_L9)]
      val () = checkBool "the pinned levels differ from each other"
                 (true, compress_t1_L6 <> compress_t1_L9
                        andalso compress_t1_L1 <> compress_t1_L6
                        andalso compress_t2_L1 <> compress_t2_L4
                        andalso compress_t2_L4 <> compress_t2_L6
                        andalso compress_t2_L6 <> compress_t2_L9)
      val a = String.substring (t1, 0, flushIn1)
      val b = String.substring (t1, flushIn1, flushIn2 - flushIn1)
      val c = String.extract (t1, flushIn2, NONE)
      val flushed =
        let
          val e = Deflate.start {level = 6}
          val (o1, e) = Deflate.write (e, a)
          val (o2, e) = Deflate.flush (e, Deflate.SyncFlush)
          val (o3, e) = Deflate.write (e, b)
          val (o4, e) = Deflate.flush (e, Deflate.FullFlush)
          val (o5, e) = Deflate.write (e, c)
        in
          String.concat [o1, o2, o3, o4, o5, Deflate.finish e]
        end
      val () = pin ("write, sync flush, write, full flush, write, finish", stream_flush_t1_L6,
                    flushed, rawBack t1)
      val marker = "\000\000\255\255"
      val () = checkBool "pinned flush points: marker, and the input so far decodes"
                 (true, String.substring (stream_flush_t1_L6, flushCut1 - 4, 4) = marker
                        andalso String.substring (stream_flush_t1_L6, flushCut2 - 4, 4) = marker
                        andalso (case S.feed (S.init {format = S.Raw},
                                              String.substring (stream_flush_t1_L6, 0, flushCut1)) of
                                     S.Ok (out, _) => out = a
                                   | S.Err _ => false)
                        andalso (case S.feed (S.init {format = S.Raw},
                                              String.substring (stream_flush_t1_L6, 0, flushCut2)) of
                                     S.Ok (out, _) => out = a ^ b
                                   | S.Err _ => false))
      val () = checkBool "pinned full flush: a new decoder can start after it"
                 (true, Inflate.inflate (String.extract (stream_flush_t1_L6, flushCut2, NONE)) = SOME c)
      val () = pin ("deflateWithDict level 9", dict_raw_t1_L9,
                    Deflate.deflateWithDict {level = 9, dict = dict} t1,
                    fn s => Inflate.inflateWithDict {dict = dict} s = SOME t1
                            andalso Inflate.inflate s <> SOME t1
                            andalso drive S.feed (S.initWithDict {format = S.Raw, dict = dict},
                                                  pieces (s, 7)) = (t1, S.Ok ()))
      val () = pin ("deflateZlibWithDict level 6", dict_zlib_t1_L6,
                    Zlib.deflateZlibWithDict {level = 6, dict = dict} t1,
                    fn s => Zlib.inflateZlibWithDict {dict = dict} s = SOME t1
                            andalso err (S.decode {format = S.ZlibFmt} s)
                                    = SOME (S.NeedDictionary (Zlib.adler32 dict))
                            andalso #1 (drive S.feed (S.initWithDict {format = S.ZlibFmt, dict = dict},
                                                      [s])) = t1)
      val dictFlushed =
        let
          val e = Deflate.startWithDict {level = 4, dict = dict}
          val (o1, e) = Deflate.write (e, a)
          val (o2, e) = Deflate.flush (e, Deflate.SyncFlush)
          val (o3, e) = Deflate.write (e, b ^ c)
        in
          String.concat [o1, o2, o3, Deflate.finish e]
        end
      val () = pin ("startWithDict level 4, write, sync flush, write, finish",
                    stream_dict_flush_t1_L4, dictFlushed,
                    fn s => Inflate.inflateWithDict {dict = dict} s = SOME t1)
      val () = pin ("gzipWith level 6, every header field", gzipWith_t1_L6,
                    getOpt (Zlib.gzipWith {level = 6, header = pinnedHeader} t1, ""),
                    fn s => Zlib.inflateGzip s = SOME t1
                            andalso Zlib.gunzipMembers s = SOME [(pinnedHeader, t1)]
                            andalso ok (S.decode {format = S.GzipFmt} s) = SOME t1)

      (* ============ output limits ============ *)
      val () = section "InflateStream: output limits"
      val zeros = CharVector.tabulate (300000, fn _ => #"\000")
      val prose = FeatureTests.text (3, 30000)              (* about 150 KB *)
      val noise = randStr (9, 200000)
      val zStream = Deflate.compress {level = 9} zeros      (* long matches *)
      val pStream = Deflate.compress {level = 1} prose      (* literals, matches *)
      val nStream = Deflate.compress {level = 6} noise      (* stored blocks *)
      fun lim m s = S.decodeMax {format = S.Raw, maxOutput = m} s
      (* around the sizes at which the window buffer grows and slides *)
      val marks = [~5, 0, 1, 2, 257, 258, 259, 1023, 1024, 1025, 32767, 32768,
                   32769, 65535, 65536, 98303, 98304, 98305, 131071, 131072,
                   131073, 163840, 196607, 196608, 196609]
      fun limits (name, stream, x) =
        let val n = String.size x in
          checkBool (name ^ ": OutputLimit below the size, the output from the size on")
            (true, List.all (fn m => if Int.max (m, 0) >= n then ok (lim m stream) = SOME x
                                     else err (lim m stream) = SOME S.OutputLimit)
                            (marks @ [n - 2, n - 1, n, n + 1, 2 * n]))
        end
      val () = limits ("zeros", zStream, zeros)
      val () = limits ("prose", pStream, prose)
      val () = limits ("stored", nStream, noise)
      val () = limits ("short", compress_t1_L6, t1)
      val () = limits ("empty", Deflate.compress {level = 6} "", "")
      val () = checkBool "the limit counts all the members of a gzip file"
                 (true,
                  let
                    val g = Zlib.gzip {level = 6} t1 ^ Zlib.gzip {level = 6} t2
                    val n = String.size t1 + String.size t2
                    fun go m = S.decodeMax {format = S.GzipFmt, maxOutput = m} g
                  in
                    ok (go n) = SOME (t1 ^ t2)
                    andalso err (go (n - 1)) = SOME S.OutputLimit
                    andalso err (go (String.size t1)) = SOME S.OutputLimit
                    andalso err (go 0) = SOME S.OutputLimit
                  end)
      val () = checkBool "zlib: the limit is reported before the checksum"
                 (true, err (S.decodeMax {format = S.ZlibFmt, maxOutput = 10} V.zlibL6)
                        = SOME S.OutputLimit
                        andalso ok (S.decodeMax {format = S.ZlibFmt, maxOutput = String.size t1}
                                      V.zlibL6) = SOME t1)
      (* a limit on the state, input in pieces: what came out before the error
         is the beginning of the data and within the limit *)
      fun stateLimit (stream, x, k) m =
        let
          val (out, res) =
            drive S.feed (S.withLimit {maxOutput = m} (S.init {format = S.Raw}),
                          pieces (stream, k))
        in
          if m >= String.size x then out = x andalso res = S.Ok ()
          else res = S.Err S.OutputLimit andalso String.size out <= m
               andalso String.isPrefix out x
        end
      val () = checkBool "withLimit, pieces of 1000 bytes"
                 (true, List.all (stateLimit (pStream, prose, 1000))
                                 [0, 1, 5000, 100000, String.size prose - 1,
                                  String.size prose, String.size prose + 1])
      val () = checkBool "withLimit, pieces of 7 bytes, long matches"
                 (true, List.all (stateLimit (zStream, zeros, 7))
                                 [0, 1, 258, 131072, 299999, 300000])
      val () = checkBool "withLimit, one byte at a time"
                 (true, List.all (stateLimit (compress_t2_L6, t2, 1))
                                 (upTo (String.size t2 + 1)))
      val () = checkBool "output stops close to the limit: at most one piece's worth short"
                 (true,
                  let
                    val (out, _) = drive S.feed (S.withLimit {maxOutput = 100000}
                                                   (S.init {format = S.Raw}),
                                                 pieces (nStream, 100))
                  in
                    String.size out <= 100000 andalso String.size out > 100000 - 200
                  end)
      val half = String.size pStream div 2
      val first = String.substring (pStream, 0, half)
      val second = String.extract (pStream, half, NONE)
      val firstOut = case S.feed (S.init {format = S.Raw}, first) of
                         S.Ok (out, _) => out | S.Err _ => ""
      val k1 = String.size firstOut
      val () = checkBool "feedMax: the limit is for one call"
                 (true,
                  k1 > 0
                  andalso err (S.feedMax {maxOutput = k1 - 1} (S.init {format = S.Raw}, first))
                          = SOME S.OutputLimit
                  andalso (case S.feedMax {maxOutput = k1} (S.init {format = S.Raw}, first) of
                               S.Ok (out, st) =>
                                 out = firstOut
                                 (* the next call has its own limit *)
                                 andalso (case S.feedMax {maxOutput = String.size prose - k1}
                                                 (st, second) of
                                              S.Ok (out2, st2) =>
                                                out ^ out2 = prose andalso S.isDone st2
                                            | S.Err _ => false)
                                 andalso err (S.feedMax {maxOutput = String.size prose - k1 - 1}
                                                (st, second)) = SOME S.OutputLimit
                                 (* and the state is still good after that error *)
                                 andalso (case S.feed (st, second) of
                                              S.Ok (out2, _) => out ^ out2 = prose
                                            | S.Err _ => false)
                             | S.Err _ => false))
      val () = checkBool "feedMax: a negative limit is 0; no output needs no room"
                 (true,
                  err (S.feedMax {maxOutput = ~1} (S.init {format = S.Raw}, first))
                  = SOME S.OutputLimit
                  andalso (case S.feedMax {maxOutput = ~1} (S.init {format = S.GzipFmt},
                                                           String.substring (V.gzipCmd1, 0, 10)) of
                               S.Ok (out, _) => out = ""
                             | S.Err _ => false))
      val () = checkBool "feedMax and withLimit together: the smaller one holds"
                 (true,
                  let
                    val st = S.withLimit {maxOutput = k1 - 1} (S.init {format = S.Raw})
                    val st' = S.withLimit {maxOutput = k1 + 5} (S.init {format = S.Raw})
                  in
                    err (S.feedMax {maxOutput = k1 + 5} (st, first)) = SOME S.OutputLimit
                    andalso err (S.feedMax {maxOutput = k1 - 1} (st', first)) = SOME S.OutputLimit
                    andalso (case S.feedMax {maxOutput = k1} (st', first) of
                                 (* 5 bytes are left of the state's limit *)
                                 S.Ok (_, st2) =>
                                   err (S.feed (st2, second)) = SOME S.OutputLimit
                               | S.Err _ => false)
                  end)
      val () = checkBool "withLimit again replaces the limit"
                 (true,
                  case S.feed (S.withLimit {maxOutput = k1} (S.init {format = S.Raw}), first) of
                      S.Ok (out, st) =>
                        err (S.feed (st, second)) = SOME S.OutputLimit
                        andalso (case S.feed (S.withLimit {maxOutput = String.size prose} st,
                                              second) of
                                     S.Ok (out2, st2) => out ^ out2 = prose andalso S.isDone st2
                                   | S.Err _ => false)
                    | S.Err _ => false)
      val () = checkBool "with a dictionary: the dictionary does not count"
                 (true,
                  let
                    fun go m = drive S.feed
                                 (S.withLimit {maxOutput = m}
                                    (S.initWithDict {format = S.ZlibFmt, dict = dict}),
                                  [dict_zlib_t1_L6])
                  in
                    go (String.size t1) = (t1, S.Ok ())
                    andalso #2 (go (String.size t1 - 1)) = S.Err S.OutputLimit
                  end)

      val () = section "InflateStream: the size one call can return"
      val big = S.maxFeedOutput
      val () = checkBool "maxFeedOutput is 2^31 - 1" (true, big = 2147483647)
      val () = checkBool "fits: small numbers"
                 (true, S.fits {limit = 10, produced = 0, more = 10}
                        andalso S.fits {limit = 10, produced = 4, more = 6}
                        andalso not (S.fits {limit = 10, produced = 4, more = 7})
                        andalso S.fits {limit = 0, produced = 0, more = 0}
                        andalso not (S.fits {limit = 0, produced = 0, more = 1})
                        andalso not (S.fits {limit = 5, produced = 6, more = 0}))
      val () = checkBool "fits: at the largest size, where a sum would overflow"
                 (true,
                  (S.fits {limit = big, produced = 0, more = big}
                   andalso S.fits {limit = big, produced = big, more = 0}
                   andalso S.fits {limit = big, produced = big - 1, more = 1}
                   andalso S.fits {limit = big, produced = big - 131072, more = 131072}
                   andalso not (S.fits {limit = big, produced = big, more = 1})
                   andalso not (S.fits {limit = big, produced = big - 1, more = 2})
                   andalso not (S.fits {limit = big, produced = big - 131071, more = 131072})
                   andalso not (S.fits {limit = big, produced = 1, more = big})
                   andalso not (S.fits {limit = big, produced = big, more = big})
                   andalso not (S.fits {limit = big - 1, produced = big - 1, more = big}))
                  handle Overflow => false)
      val () = checkBool "a limit above maxFeedOutput is accepted"
                 (true, ok (S.decodeMax {format = S.Raw, maxOutput = big} zStream) = SOME zeros
                        andalso #1 (drive (S.feedMax {maxOutput = big})
                                      (S.withLimit {maxOutput = big} (S.init {format = S.Raw}),
                                       pieces (pStream, 5000))) = prose)
      val () = checkString "errorToString OutputLimit"
                 ("more output than the limit allows", S.errorToString S.OutputLimit)
      val () = checkString "errorToString OutputTooLarge"
                 ("more output than one call can return", S.errorToString S.OutputTooLarge)
      (* every result is a value: nothing is raised on hostile input *)
      val hostile =
        [ "", "\000", "\255", "\031\139", "\120\156", randStr (1, 1), randStr (2, 50),
          randStr (3, 5000), "\120\156" ^ randStr (4, 3000),
          String.substring (V.gzipCmd1, 0, 10) ^ randStr (5, 3000),
          zStream ^ zStream, String.substring (zStream, 0, String.size zStream - 1),
          V.matchAtStart, V.fixedSym286, V.fixedDist30 ]
        @ List.tabulate (60, fn i => "\005" ^ randStr (100 + i, 40))      (* dynamic headers *)
        @ List.tabulate (60, fn i => "\003" ^ randStr (200 + i, 40))      (* fixed blocks *)
      val () = checkBool "no exception escapes, whatever the input and the limit"
                 (true,
                  List.all
                    (fn s =>
                       List.all
                         (fn fmt =>
                            (ignore (S.decode {format = fmt} s);
                             ignore (S.decodeMax {format = fmt, maxOutput = 100} s);
                             ignore (drive (S.feedMax {maxOutput = 3})
                                       (S.initWithDict {format = fmt, dict = dict}, pieces (s, 3)));
                             true) handle _ => false)
                         [S.Raw, S.ZlibFmt, S.GzipFmt])
                    hostile)
      val () = checkBool "the hostile inputs are errors, not output"
                 (true, List.all (fn s => not (isSome (ok (S.decode {format = S.GzipFmt} s))))
                                 hostile)

      (* ============ cost of small pieces, the shared window ============ *)
      val () = section "InflateStream: small pieces, checkpoints and the window buffer"
      val long = String.concat [prose, zeros, noise, FeatureTests.text (4, 20000)]
      val lStream = Deflate.compress {level = 1} long
      val single = pieces (lStream, 1)
      val timer = Timer.startRealTimer ()
      val byteWise = drive S.feed (S.init {format = S.Raw}, single)
      val elapsed = Timer.checkRealTimer timer
      val () = checkBool "a long stream one byte at a time: the right output"
                 (true, byteWise = (long, S.Ok ()))
      (* Over 250,000 calls. When every call copied the 32 KB window twice
         this took about 20 seconds on the slower compiler (and half a second
         on the faster one); now it takes a small fraction of a second on
         both, so the bound has room for a slow machine. *)
      val () = checkBool "a long stream one byte at a time: more than 250000 calls"
                 (true, String.size lStream > 250000)
      val () = checkBool "a long stream one byte at a time: within 3 seconds"
                 (true, Time.< (elapsed, Time.fromSeconds 3))
      val () = checkBool "pieces of every size class give the same output"
                 (true, List.all (fn k => drive S.feed (S.init {format = S.Raw},
                                                        pieces (lStream, k)) = (long, S.Ok ()))
                                 [2, 3, 61, 1000, 32768, 32769, 131072, 131073, 250000])
      (* matches at the full distance while the buffer slides again and again *)
      val far =
        let val x = randStr (11, 300) in
          String.concat (List.tabulate (14, fn i =>
            x ^ randStr (12 + i, 32768 - 300 + (i mod 3) - 1)))
        end
      val fStream = Deflate.compress {level = 9} far
      val () = checkBool "matches 32767 to 32769 back across slides of the buffer"
                 (true, String.size fStream < String.size far - 2000
                        andalso List.all (fn k => drive S.feed (S.init {format = S.Raw},
                                                                pieces (fStream, k)) = (far, S.Ok ()))
                                         [1, 5, 997, 40000, 500000])
      (* Checkpoints: keep every state, go on to the end, then go back to each
         kept state in turn and finish from there. The states share one buffer,
         so this fails if a later call wrote over what an earlier state needs. *)
      fun checkpoints (stream, x, k) =
        let
          val ps = Vector.fromList (pieces (stream, k))
          val np = Vector.length ps
          fun forward (i, st, outLen, acc) =
            if i >= np then List.rev ((i, st, outLen) :: acc)
            else case S.feed (st, Vector.sub (ps, i)) of
                     S.Ok (out, st') =>
                       forward (i + 1, st', outLen + String.size out, (i, st, outLen) :: acc)
                   | S.Err _ => []
          val kept = forward (0, S.init {format = S.Raw}, 0, [])
          fun rest i = List.tabulate (np - i, fn j => Vector.sub (ps, i + j))
          fun replay (i, st, outLen) =
            drive S.feed (st, rest i) = (String.extract (x, outLen, NONE), S.Ok ())
        in
          List.length kept = np + 1
          andalso List.all replay kept
          (* and again, from the last checkpoint backwards *)
          andalso List.all replay (List.rev kept)
        end
      val () = checkBool "every state of a long stream can be fed again later"
                 (true, checkpoints (lStream, long, 9973)
                        andalso checkpoints (fStream, far, 20000)
                        andalso checkpoints (zStream, zeros, 3))
      val () = checkBool "two continuations of one state, fed in turns"
                 (true,
                  let
                    (* the same tail twice, alternating call by call *)
                    val cut = String.size lStream div 3
                    val tailPieces = pieces (String.extract (lStream, cut, NONE), 4096)
                    fun turns (s1, s2, [], a1, a2) = SOME (a1, a2, s1, s2)
                      | turns (s1, s2, p :: ps, a1, a2) =
                          (case (S.feed (s1, p), S.feed (s2, p)) of
                               (S.Ok (o1, s1'), S.Ok (o2, s2')) =>
                                 turns (s1', s2', ps, o1 :: a1, o2 :: a2)
                             | _ => NONE)
                  in
                    case S.feed (S.init {format = S.Raw}, String.substring (lStream, 0, cut)) of
                        S.Err _ => false
                      | S.Ok (head, st) =>
                          (case turns (st, st, tailPieces, [], []) of
                               SOME (a1, a2, s1, s2) =>
                                 head ^ String.concat (List.rev a1) = long
                                 andalso a1 = a2 andalso S.isDone s1 andalso S.isDone s2
                             | NONE => false)
                  end)
      val () = checkBool "a failed feed does not disturb the state or its successors"
                 (true,
                  let
                    (* two parts with a sync flush between them, so the second
                       starts on a byte *)
                    val cut = 50000
                    val e = Deflate.start {level = 6}
                    val (o1, e) = Deflate.write (e, String.substring (long, 0, cut))
                    val (o2, e) = Deflate.flush (e, Deflate.SyncFlush)
                    val (o3, e) = Deflate.write (e, String.extract (long, cut, NONE))
                    val head = o1 ^ o2
                    val tail = o3 ^ Deflate.finish e
                  in
                    case S.feed (S.init {format = S.Raw}, head) of
                        S.Err _ => false
                      | S.Ok (out1, st) =>
                          out1 = String.substring (long, 0, cut)
                          (* each of these writes output before it fails *)
                          andalso err (S.feed (st, tail ^ "x")) = SOME S.TrailingData
                          andalso err (S.feedMax {maxOutput = 5000} (st, tail))
                                  = SOME S.OutputLimit
                          andalso err (S.feed (st, "\007")) = SOME S.BadBlockType
                          andalso (case S.feed (st, tail) of
                                       S.Ok (out, st') => out1 ^ out = long andalso S.isDone st'
                                     | S.Err _ => false)
                  end)
      val () = checkBool "3000 gzip members one byte at a time"
                 (true,
                  let
                    val members = List.tabulate (3000, fn i => Int.toString i ^ " member\n")
                    val file = String.concat (List.map (Zlib.gzip {level = 6}) members)
                  in
                    drive S.feed (S.init {format = S.GzipFmt}, pieces (file, 1))
                    = (String.concat members, S.Ok ())
                  end)

      (* ============ which error a bad header gives ============ *)
      val () = section "InflateStream: bad header or truncated"
      fun gz s = S.decode {format = S.GzipFmt} s
      fun zl s = S.decode {format = S.ZlibFmt} s
      fun errIs name (r, e) = checkBool name (true, err r = SOME e)
      val () = errIs "gzip: one wrong byte is BadHeader" (gz "\000", S.BadHeader)
      val () = errIs "gzip: a wrong second byte" (gz "\031\140", S.BadHeader)
      val () = errIs "gzip: a wrong method byte" (gz "\031\139\007", S.BadHeader)
      val () = errIs "gzip: a reserved flag bit" (gz "\031\139\008\032", S.BadHeader)
      val () = checkBool "gzip: every proper prefix of the fixed header is Truncated"
                 (true, List.all (fn k => err (gz (String.substring (V.gzipCmd1, 0, k)))
                                          = SOME S.Truncated) (upTo 9))
      val () = errIs "zlib: a first byte with another method is BadHeader" (zl "\121", S.BadHeader)
      val () = errIs "zlib: a first byte with a window above 32 KB" (zl "\136", S.BadHeader)
      val () = errIs "zlib: a good first byte alone is Truncated" (zl "\120", S.Truncated)
      val () = errIs "zlib: FCHECK needs both bytes" (zl "\120\157", S.BadHeader)
      val () = checkBool "feed reports the bad byte at once, not when the header is complete"
                 (true,
                  err (S.feed (S.init {format = S.GzipFmt}, "\031\140")) = SOME S.BadHeader
                  andalso err (S.feed (S.init {format = S.ZlibFmt}, "\009")) = SOME S.BadHeader
                  andalso (case S.feed (S.init {format = S.GzipFmt}, "\031") of
                               S.Ok (_, st) => err (S.feed (st, "\140")) = SOME S.BadHeader
                                               andalso isSome (ok (S.feed (st, "\139")))
                             | S.Err _ => false))
      val () = checkBool "the same error however the bad header is cut"
                 (true,
                  let val bad = VectorTests.setByte (V.gzipAllFields, 2, 9) in
                    List.all (fn k => #2 (drive S.feed (S.init {format = S.GzipFmt},
                                                        pieces (bad, k))) = S.Err S.BadHeader)
                             [1, 2, 3, 4, 9, 10, 11, 1000]
                  end)
      val () = errIs "gzip: a wrong byte after a member is BadHeader"
                 (gz (V.gzipCmd1 ^ "\000"), S.BadHeader)
      val () = errIs "gzip: the start of another member is Truncated"
                 (gz (V.gzipCmd1 ^ "\031\139\008"), S.Truncated)
      val h = pinnedHcrcAt
      val flipped = Char.chr (255 - Char.ord (String.sub (gzipWith_t1_L6, h)))
      val () = checkBool "gzip header CRC: a wrong first byte is BadHeader, a right one waits"
                 (true,
                  err (gz (String.substring (gzipWith_t1_L6, 0, h) ^ str flipped)) = SOME S.BadHeader
                  andalso err (gz (String.substring (gzipWith_t1_L6, 0, h + 1))) = SOME S.Truncated
                  andalso err (gz (VectorTests.setByte (gzipWith_t1_L6, h + 1,
                                     255 - Char.ord (String.sub (gzipWith_t1_L6, h + 1)))))
                          = SOME S.BadHeader)

      (* ============ the every-length sweep really covers every length ============ *)
      val () = section "test inputs"
      val () = checkBool "lengthInput n has n bytes for n = 0..600"
                 (true, List.all (fn n => String.size (FeatureTests.lengthInput n) = n) (upTo 600))
      val () = checkBool "lengthInput: odd lengths are text, even ones bytes of every value"
                 (true, List.all (fn n => CharVector.all (fn c => Char.ord c < 128)
                                            (FeatureTests.lengthInput n))
                                 [1, 3, 7, 15, 21, 23, 31, 599]
                        andalso CharVector.exists (fn c => Char.ord c >= 128)
                                  (FeatureTests.lengthInput 600))
    in
      ()
    end
end
