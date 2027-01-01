(* Tests for the additions: optional headers, bestBy, integer q-values, strict
   parsing, serialisation, ranking, media ranges with parameters, RFC 4647
   filtering and lookup, and the sml-http entry points.

   All headers, tags and expected values here were written for this file. The
   rules they exercise are those of RFC 9110 12.4.2, 12.5.1, 12.5.3, 12.5.4
   and RFC 4647 3.3.1, 3.3.2, 3.4. *)

structure NegotiateFeatureTests =
struct
  open Harness
  structure N = Negotiate
  structure L = LangRange

  fun optStr NONE = "NONE"
    | optStr (SOME s) = "SOME " ^ s

  fun optInt NONE = "NONE"
    | optInt (SOME i) = "SOME " ^ Int.toString i

  fun milli q = N.qMilli { value = "", q = q }

  fun showEntries es =
    List.map (fn (e : N.entry) => #value e ^ "@" ^ Int.toString (N.qMilli e)) es

  fun showRank ps =
    List.map (fn (off, q) => off ^ "@" ^ Int.toString (milli q)) ps

  fun showStrict NONE = ["NONE"]
    | showStrict (SOME es) = showEntries es

  (* ---- a small deterministic generator (32-bit linear congruential) ---- *)
  val seed = ref (0wx2545F491 : Word32.word)
  fun reseed w = seed := w
  fun next n =
    ( seed := !seed * 0w1664525 + 0w1013904223
    ; Word32.toInt (Word32.>> (!seed, 0w9)) mod n )
  fun pick xs = List.nth (xs, next (List.length xs))
  fun tabulate (n, f) = List.tabulate (n, f)

  (* did the thunk finish without raising? *)
  fun total f = (ignore (f ()); true) handle _ => false

  (* ------------------------------------------------------------------ *)
  fun optionalHeaders () =
    let
      val () = section "optional headers"
      fun m (h, offers) = optStr (N.acceptMediaOpt { header = h, offers = offers })
      fun l (h, offers) = optStr (N.acceptLanguageOpt { header = h, offers = offers })
      val () = checkString "absent Accept -> first offer"
                 ("SOME a/b", m (NONE, ["a/b", "c/d"]))
      val () = checkString "absent Accept, no offers" ("NONE", m (NONE, []))
      val () = checkString "present Accept is acceptMedia"
                 ("SOME c/d", m (SOME "a/b;q=0.1, c/d", ["a/b", "c/d"]))
      val () = checkString "present Accept that excludes everything"
                 ("NONE", m (SOME "x/y", ["a/b", "c/d"]))
      val () = checkString "present empty Accept -> first offer"
                 ("SOME a/b", m (SOME "", ["a/b", "c/d"]))
      val () = checkString "absent Accept-Language -> first offer"
                 ("SOME nl", l (NONE, ["nl", "sv"]))
      val () = checkString "present Accept-Language is acceptLanguage"
                 ("SOME sv-FI", l (SOME "nl;q=0.2, sv", ["nl", "sv-FI"]))
      val () = checkString "present Accept-Language without a match"
                 ("NONE", l (SOME "pt", ["nl", "sv-FI"]))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun genericSelection () =
    let
      val () = section "best and bestBy with caller-supplied matchers"
      val es = N.parse "alpha;q=0.4, beta;q=0.9, gamma;q=0"
      (* an entry covers an offer that starts with the same letter *)
      fun sameInitial (a, off) =
        String.size a > 0 andalso String.size off > 0
        andalso String.sub (a, 0) = String.sub (off, 0)
      val () = checkString "best: highest q among matches"
                 ("SOME Bravo", optStr (N.best { matches = sameInitial } es ["Apple", "Bravo", "Gulf"]))
      val () = checkString "best: the predicate sees a lowercased offer, result is verbatim"
                 ("SOME APPLE", optStr (N.best { matches = sameInitial } es ["APPLE", "Gulf"]))
      val () = checkString "best: q=0 is not acceptable"
                 ("NONE", optStr (N.best { matches = sameInitial } es ["Gulf"]))
      val () = checkString "best: tie goes to the earlier offer"
                 ("SOME b2", optStr (N.best { matches = sameInitial } es ["b2", "b1"]))
      val () = checkString "best: no entries"
                 ("NONE", optStr (N.best { matches = fn _ => true } [] ["x"]))
      val () = checkString "best: no offers"
                 ("NONE", optStr (N.best { matches = fn _ => true } es []))
      (* rank = length of the common prefix, at least one character *)
      fun commonPrefix (a, off) =
        let
          val n = Int.min (String.size a, String.size off)
          fun go i = if i < n andalso String.sub (a, i) = String.sub (off, i) then go (i + 1) else i
          val k = go 0
        in
          if k = 0 then NONE else SOME k
        end
      val es2 = N.parse "ab;q=0.9, abc;q=0.1, abd;q=0.5, x;q=0.2"
      fun by offers = optStr (N.bestBy { specificity = commonPrefix } es2 offers)
      val () = checkString "bestBy: the most specific entry sets the q"
                 ("SOME abd1", by ["abc1", "abd1"])
      val () = checkString "bestBy: a less specific entry with higher q does not win"
                 ("SOME xyz", by ["abc1", "xyz"])
      val () = checkString "bestBy: falls back to the shorter entry"
                 ("SOME abz", by ["abc1", "abz"])
      val () = checkString "bestBy: nothing covers the offer" ("NONE", by ["q"])
      val () = checkString "bestBy: equal rank takes the higher q"
                 ("SOME k1", optStr (N.bestBy { specificity = fn (_, off) => if off = "k1" then SOME 1 else NONE }
                                       (N.parse "p;q=0.1, r;q=0.6") ["k0", "k1"]))
      val () = checkString "bestBy: constant rank agrees with best"
                 (optStr (N.best { matches = sameInitial } es ["gulf", "apple", "bravo"]),
                  optStr (N.bestBy { specificity = fn p => if sameInitial p then SOME 7 else NONE }
                            es ["gulf", "apple", "bravo"]))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun pad3 m = StringCvt.padLeft #"0" 3 (Int.toString m)

  fun qValues () =
    let
      val () = section "strict q-values (RFC 9110 12.4.2)"
      fun q s = optInt (N.parseQ s)
      val () = checkString "0" ("SOME 0", q "0")
      val () = checkString "1" ("SOME 1000", q "1")
      val () = checkString "0." ("SOME 0", q "0.")
      val () = checkString "1." ("SOME 1000", q "1.")
      val () = checkString "0.5" ("SOME 500", q "0.5")
      val () = checkString "0.05" ("SOME 50", q "0.05")
      val () = checkString "0.005" ("SOME 5", q "0.005")
      val () = checkString "0.999" ("SOME 999", q "0.999")
      val () = checkString "1.000" ("SOME 1000", q "1.000")
      val () = checkString "1.00" ("SOME 1000", q "1.00")
      val bad = [ "", " ", ".5", "0.5 ", " 0.5", "0.5000", "0.1234", "1.001", "1.5", "2"
                , "10", "00", "01", "-0", "+1", "1e0", "0e0", "0x1", "nan", "inf", "abc"
                , "0,5", "0.5a", "0..5", "0.-5", "1.0000", "\t1", "0.5\n", "~1", "0.~5" ]
      val () = checkInt "malformed q-values all rejected"
                 (List.length bad, List.length (List.filter (fn s => N.parseQ s = NONE) bad))
      (* every thousandth, written with three, and where possible two and one decimals *)
      fun three m = N.parseQ ("0." ^ pad3 m) = SOME m
      fun two m = m mod 10 <> 0 orelse N.parseQ ("0." ^ String.substring (pad3 m, 0, 2)) = SOME m
      fun one m = m mod 100 <> 0 orelse N.parseQ ("0." ^ String.substring (pad3 m, 0, 1)) = SOME m
      val ms = tabulate (1000, fn m => m)
      val () = checkInt "0.000 .. 0.999 with three decimals"
                 (1000, List.length (List.filter three ms))
      val () = checkInt "with two decimals" (1000, List.length (List.filter two ms))
      val () = checkInt "with one decimal" (1000, List.length (List.filter one ms))

      val () = section "qMilli"
      fun qm h = List.map N.qMilli (N.parse h)
      val () = checkIntList "parse q in thousandths"
                 ([800, 1000, 1, 999, 0, 1000, 333],
                  qm "a;q=0.8, b, c;q=0.001, d;q=0.999, e;q=0, f;q=1.0, g;q=0.333")
      val () = checkIntList "clamped by parse" ([1000, 0], qm "a;q=7, b;q=-3")
      val () = checkIntList "rounds to nearest" ([124, 123], qm "a;q=0.1236, b;q=0.1234")
      val () = checkInt "NaN counts as 0" (0, N.qMilli { value = "x", q = 0.0 / 0.0 })
      val () = checkInt "out of range low" (0, N.qMilli { value = "x", q = ~5.0 })
      val () = checkInt "out of range high" (1000, N.qMilli { value = "x", q = 1E300 })
      val () = checkInt "infinity" (1000, N.qMilli { value = "x", q = Real.posInf })
      val () = checkInt "every thousandth survives the real"
                 (1001, List.length (List.filter (fn m => milli (Real.fromInt m / 1000.0) = m)
                                       (tabulate (1001, fn m => m))))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun strictParsing () =
    let
      val () = section "parseStrict"
      fun s h = showStrict (N.parseStrict h)
      val () = checkStringList "plain list"
                 (["text/html@800", "application/json@1000"], s "text/html;q=0.8, application/json")
      val () = checkStringList "lowercases values, any case of q"
                 (["en-gb@500"], s "EN-gb;Q=0.5")
      val () = checkStringList "wildcards are tokens"
                 (["*@100", "*/*@200", "text/*@300"], s "*;q=0.1,*/*;q=0.2,text/*;q=0.3")
      val () = checkStringList "whitespace around ; and ,"
                 (["a@500", "b@1000"], s " a \t; q=0.5 ,\tb ")
      val () = checkStringList "empty elements are skipped"
                 (["a@1000", "b@1000"], s ",, a, ,\t,b,,")
      val () = checkStringList "empty field" ([], s "")
      val () = checkStringList "only separators" ([], s " , ,")
      val () = checkStringList "other parameters, token and quoted"
                 (["a/b@250"], s "a/b;level=1;note=\"x, y; q=0.9\";q=0.25;ext=z")
      val () = checkStringList "quoted pair inside a value"
                 (["a/b@1000"], s "a/b;t=\"say \\\"hi\\\"\"")
      val () = checkStringList "empty quoted string" (["a@1000"], s "a;t=\"\"")
      val bad =
        [ "a;q=abc", "a;q=", "a;q=1.5", "a;q=.5", "a;q=0.5000", "a;q=1e0", "a;q=nan"
        , "a;q= 0.5", "a;q =0.5", "a;q=0.5;q=0.5", "a;q=0.1;Q=0.2"
        , ";q=0.5", "a;", "a;;q=0.5", "a;b", "a;=b", "a;b=", "a;b=c d"
        , "a b", "a/b/c", "/b", "a/", "a/b c", "a@b", "a;b=\"c", "a;b=\"c\"d"
        , "a;b=\"c\\\"", "a;b=c\"d\"", "a, b;q=x", "a\n", "a,\n", "a;b=\"\n\""
        , "a;b=\"\127\"", "\000", "a, (b)", "a;b=[c]", "a;b c=d", "\"a\"" ]
      val () = checkInt "malformed lists all give NONE"
                 (List.length bad, List.length (List.filter (fn h => not (Option.isSome (N.parseStrict h))) bad))
      val () = checkBool "one bad element spoils the list"
                 (false, Option.isSome (N.parseStrict "a;q=0.5, b;q=0.5x, c"))
      val () = checkBool "the same list without it is fine"
                 (true, Option.isSome (N.parseStrict "a;q=0.5, c"))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  val tokenAlphabet = ["a", "text/html", "x-y/z+w", "*", "*/*", "en-us", "t.1", "b_c~d"]

  fun randomEntries n =
    tabulate (n, fn _ => (pick tokenAlphabet, if next 4 = 0 then 1000 else next 1001))

  fun serialisation () =
    let
      val () = section "toString"
      fun mk (v, m) : N.entry = { value = v, q = Real.fromInt m / 1000.0 }
      fun ts xs = N.toString (List.map mk xs)
      val () = checkString "q=1 is left out" ("a, b/c", ts [("a", 1000), ("b/c", 1000)])
      val () = checkString "trailing zeros removed"
                 ("a;q=0.5, b;q=0.25, c;q=0.125, d;q=0.05, e;q=0.005, f;q=0.1, g;q=0.01"
                 , ts [("a", 500), ("b", 250), ("c", 125), ("d", 50), ("e", 5), ("f", 100), ("g", 10)])
      val () = checkString "q=0" ("a;q=0", ts [("a", 0)])
      val () = checkString "empty list" ("", ts [])
      val () = checkString "single" ("zz;q=0.999", ts [("zz", 999)])
      val () = checkString "a NaN q is written as 0"
                 ("n;q=0", N.toString [{ value = "n", q = 0.0 / 0.0 }])
      val () = checkString "rounded to three decimals"
                 ("a;q=0.333, b;q=0.667", N.toString [{ value = "a", q = 1.0 / 3.0 }, { value = "b", q = 2.0 / 3.0 }])
      val () = checkString "what parse read"
                 ("text/html;q=0.8, application/json, image/*;q=0.5"
                 , N.toString (N.parse "TEXT/html ; q=0.80 ,application/json;q=1.0,image/*;q=.5"))

      val () = section "toString round trip"
      val () = reseed 0wx1234ABCD
      fun trip _ =
        let
          val xs = randomEntries (next 6)
          val text = ts xs
          val want = List.map (fn (v, m) => v ^ "@" ^ Int.toString m) xs
        in
          showStrict (N.parseStrict text) = want andalso showEntries (N.parse text) = want
        end
      val () = checkInt "parseStrict and parse read back 3000 generated lists"
                 (3000, List.length (List.filter trip (tabulate (3000, fn i => i))))
      val all = tabulate (1001, fn m => ("v", m))
      val () = checkBool "every thousandth survives one list"
                 (true, showStrict (N.parseStrict (ts all))
                        = List.map (fn (v, m) => v ^ "@" ^ Int.toString m) all)

      val () = section "sortByQ"
      fun sorted h = showEntries (N.sortByQ (N.parse h))
      val () = checkStringList "descending, stable"
                 (["b@1000", "e@1000", "a@500", "d@500", "c@100", "f@0"]
                 , sorted "a;q=0.5, b, c;q=0.1, d;q=0.5, e, f;q=0")
      val () = checkStringList "empty" ([], sorted "")
      val () = checkStringList "one" (["a@700"], sorted "a;q=0.7")
      val () = checkStringList "NaN sorts as 0, in place among zeros"
                 (["b@500", "a@0", "n@0", "c@0"]
                 , showEntries (N.sortByQ [ { value = "a", q = 0.0 }, { value = "n", q = 0.0 / 0.0 }
                                          , { value = "b", q = 0.5 }, { value = "c", q = 0.0 } ]))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* An independent model of the selection rule, for the exhaustive check
     below. Entries are (range, thousandths); `spec` ranks a range against a
     lowercase offer. *)
  fun modelScore spec entries offer =
    let
      val covering =
        List.mapPartial (fn (r, m) => Option.map (fn k => (k, m)) (spec (r, offer))) entries
      val top = List.foldl (fn ((k, _), b) => Int.max (k, b)) ~1 covering
    in
      if top < 0 then NONE
      else SOME (List.foldl (fn ((k, m), b) => if k = top then Int.max (m, b) else b) 0 covering)
    end

  (* acceptable offers, best first, by repeated selection of the maximum *)
  fun modelRank scoreOf offers =
    let
      val scoredOffers =
        List.mapPartial (fn off => case scoreOf off of
                                       SOME m => if m > 0 then SOME (off, m) else NONE
                                     | NONE => NONE) offers
      fun insert (x as (_, m : int), []) = [x]
        | insert (x as (_, m), (y as (_, m')) :: rest) =
            if m > m' then x :: y :: rest else y :: insert (x, rest)
    in
      List.foldl insert [] scoredOffers
    end

  fun showModel ps = List.map (fn (off, m) => off ^ "@" ^ Int.toString m) ps

  fun lowerStr s = String.map Char.toLower s

  fun mediaSpec (r, off) =
    if r = "*/*" then SOME 0
    else if r = off then SOME 2
    else if String.isSuffix "/*" r
            andalso String.isPrefix (String.substring (r, 0, String.size r - 1)) off
    then SOME 1
    else NONE

  fun encodingSpec (r, off) =
    if r = off then SOME 1 else if r = "*" then SOME 0 else NONE

  fun languageSpec (r, off) =
    if r = "*" then SOME 0
    else if r = off orelse String.isPrefix (r ^ "-") off then SOME (String.size r)
    else NONE

  val weights = [(0, "0"), (500, "0.5"), (1000, "1")]

  (* every header of one to three elements over ranges x weights *)
  fun headersOver ranges =
    let
      val elements =
        List.concat (List.map (fn r => List.map (fn (m, text) => ((r, m), r ^ ";q=" ^ text)) weights) ranges)
      val one = List.map (fn (e, t) => ([e], t)) elements
      fun extend hs =
        List.concat (List.map (fn (es, t) => List.map (fn (e, t') => (es @ [e], t ^ ", " ^ t')) elements) hs)
      val two = extend one
      val three = extend two
    in
      one @ two @ three
    end

  fun exhaustive () =
    let
      val () = section "every header over 4 ranges x 3 weights, up to 3 elements"
      fun head [] = "NONE"
        | head (x :: _) = "SOME " ^ x

      (* Accept *)
      val mediaHeaders = headersOver ["text/html", "text/*", "*/*", "image/png"]
      val mediaOffers = [ ["Text/HTML", "text/plain", "image/png", "application/json"]
                        , ["application/json", "image/png", "text/plain", "text/html"] ]
      fun mediaOk (entries, text) =
        List.all
          (fn offers =>
             let
               val want = modelRank (fn off => modelScore mediaSpec entries (lowerStr off)) offers
               val wantHead = head (List.map #1 want)
               val h = SOME text
             in
               showRank (N.rankMedia { header = h, offers = offers }) = showModel want
               andalso showRank (N.rankMediaParams { header = h, offers = offers }) = showModel want
               andalso optStr (N.acceptMedia { header = text, offers = offers }) = wantHead
               andalso optStr (N.acceptMediaOpt { header = h, offers = offers }) = wantHead
               andalso optStr (N.acceptMediaParams { header = h, offers = offers }) = wantHead
             end)
          mediaOffers
      val () = checkInt "number of headers" (1884, List.length mediaHeaders)
      val () = checkInt "Accept: five functions agree with the model"
                 (1884, List.length (List.filter mediaOk mediaHeaders))

      (* Accept-Encoding, with the identity default *)
      val encodingHeaders = headersOver ["gzip", "identity", "*", "br"]
      val encodingOffers = [ ["GZip", "Identity", "zstd"], ["identity", "br", "gzip"], ["br", "zstd"] ]
      fun encodingOk (entries, text) =
        List.all
          (fn offers =>
             let
               val listed = modelRank (fn off => modelScore encodingSpec entries (lowerStr off)) offers
               val want =
                 case modelScore encodingSpec entries "identity" of
                     SOME _ => listed
                   | NONE => listed @ List.map (fn off => (off, 1))
                                        (List.filter (fn off => lowerStr off = "identity") offers)
               val wantHead = head (List.map #1 want)
               val h = SOME text
             in
               showRank (N.rankEncoding { header = h, offers = offers }) = showModel want
               andalso optStr (N.acceptEncoding { header = text, offers = offers }) = wantHead
               andalso optStr (N.acceptEncodingOpt { header = h, offers = offers }) = wantHead
             end)
          encodingOffers
      val () = checkInt "Accept-Encoding: three functions agree with the model"
                 (1884, List.length (List.filter encodingOk encodingHeaders))

      (* Accept-Language *)
      val languageHeaders = headersOver ["en", "en-us", "*", "fr"]
      val languageOffers = [ ["en-GB", "EN-US", "fr", "de"], ["de", "fr-CA", "en-US-x-one", "en"] ]
      fun languageOk (entries, text) =
        List.all
          (fn offers =>
             let
               val want = modelRank (fn off => modelScore languageSpec entries (lowerStr off)) offers
               val wantHead = head (List.map #1 want)
               val h = SOME text
             in
               showRank (N.rankLanguage { header = h, offers = offers }) = showModel want
               andalso optStr (N.acceptLanguage { header = text, offers = offers }) = wantHead
               andalso optStr (N.acceptLanguageOpt { header = h, offers = offers }) = wantHead
             end)
          languageOffers
      val () = checkInt "Accept-Language: three functions agree with the model"
                 (1884, List.length (List.filter languageOk languageHeaders))

      (* the strict parser reads all of them as the tolerant one does *)
      fun sameParse (_, text) = showStrict (N.parseStrict text) = showEntries (N.parse text)
      val () = checkInt "parseStrict agrees with parse on all of them"
                 (3 * 1884, List.length (List.filter sameParse (mediaHeaders @ encodingHeaders @ languageHeaders)))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun ranking () =
    let
      val () = section "ranked results"
      fun rm (h, offers) = showRank (N.rankMedia { header = h, offers = offers })
      fun re (h, offers) = showRank (N.rankEncoding { header = h, offers = offers })
      fun rl (h, offers) = showRank (N.rankLanguage { header = h, offers = offers })
      val () = checkStringList "media: best first, unacceptable left out"
                 (["b/b@900", "a/a@400", "d/d@400"]
                 , rm (SOME "a/a;q=0.4, b/b;q=0.9, c/c;q=0, d/*;q=0.4", ["a/a", "c/c", "d/d", "b/b", "e/e"]))
      val () = checkStringList "media: absent header ranks every offer at 1"
                 (["x/y@1000", "z/w@1000"], rm (NONE, ["x/y", "z/w"]))
      val () = checkStringList "media: empty header ranks every offer at 1"
                 (["x/y@1000", "z/w@1000"], rm (SOME " ", ["x/y", "z/w"]))
      val () = checkStringList "media: nothing acceptable" ([], rm (SOME "q/q", ["x/y"]))
      val () = checkStringList "media: no offers" ([], rm (SOME "*/*", []))
      val () = checkStringList "encoding: listed codings, then the default identity"
                 (["zstd@1000", "gzip@600", "identity@1"]
                 , re (SOME "gzip;q=0.6, zstd", ["identity", "gzip", "br", "zstd"]))
      val () = checkStringList "encoding: a listed identity keeps its own q"
                 (["identity@700", "gzip@600"]
                 , re (SOME "gzip;q=0.6, identity;q=0.7", ["gzip", "identity"]))
      val () = checkStringList "encoding: * covers identity"
                 (["gzip@1000", "identity@200", "br@200"]
                 , re (SOME "gzip, *;q=0.2", ["identity", "br", "gzip"]))
      val () = checkStringList "encoding: *;q=0 removes identity"
                 (["gzip@1000"], re (SOME "gzip, *;q=0", ["identity", "br", "gzip"]))
      val () = checkStringList "encoding: empty field leaves identity only"
                 (["Identity@1"], re (SOME "", ["gzip", "Identity"]))
      val () = checkStringList "encoding: absent field ranks every offer at 1"
                 (["gzip@1000", "identity@1000"], re (NONE, ["gzip", "identity"]))
      val () = checkStringList "language: longest range sets the q"
                 (["sv@800", "sv-FI@300"], rl (SOME "sv;q=0.8, sv-fi;q=0.3, nb;q=0", ["nb", "sv-FI", "sv"]))
      val () = checkStringList "language: absent" (["nb@1000"], rl (NONE, ["nb"]))
      val () = checkBool "the q is the entry's own real"
                 (true, case N.rankMedia { header = SOME "a/a;q=0.8", offers = ["a/a"] } of
                            [(_, q)] => Real.== (q, #q (hd (N.parse "a/a;q=0.8")))
                          | _ => false)
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun showRange ({ typ, subtype, params, q } : N.media_range) =
    typ ^ "/" ^ subtype
    ^ String.concat (List.map (fn (n, v) => ";" ^ n ^ "=[" ^ v ^ "]") params)
    ^ "@" ^ Int.toString (milli q)

  fun mediaRanges () =
    let
      val () = section "parseMedia"
      fun pm h = List.map showRange (N.parseMedia h)
      val () = checkStringList "types, parameters, weight"
                 (["text/csv;header=[present]@700", "image/*@1000", "*/*@100"]
                 , pm "Text/CSV; Header=present; q=0.7, image/*, */*;q=0.1")
      val () = checkStringList "quoted values lose quotes and escapes"
                 (["a/b;t=[x, y; q=0.1]@500", "c/d;t=[say \"hi\"]@1000"]
                 , pm "a/b;t=\"x, y; q=0.1\";q=0.5, c/d;t=\"say \\\"hi\\\"\"")
      val () = checkStringList "value case is kept, name case is not"
                 (["a/b;charset=[UTF-8]@1000"], pm "a/b;CharSet=UTF-8")
      val () = checkStringList "parameters after q are ignored"
                 (["a/b;x=[1]@300"], pm "a/b;x=1;q=0.3;y=2;q=0.9")
      val () = checkStringList "bare * is */*" (["*/*@200"], pm "*;q=0.2")
      val () = checkStringList "tolerant weights"
                 (["a/a@500", "b/b@1000", "c/c@123", "d/d@1000", "e/e@0", "f/f@1000", "g/g@0", "h/h@70"]
                 , pm "a/a;q=.5, b/b;q=1., c/c;q=0.12399, d/d;q=7.25, e/e;q=0, f/f;Q = 1.000, g/g;q=000.0009, h/h;q=0.07")
      val () = checkStringList "elements with a malformed weight are dropped"
                 (["k/k@1000"]
                 , pm "a/a;q=abc, b/b;q=, c/c;q=1e3, d/d;q=-1, e/e;q=nan, f/f;q=., g/g;q=0.5x, h/h;q=+1, i/i;q=0 5, j/j;q=\"1\", k/k")
      val () = checkStringList "elements that are not type/subtype are dropped"
                 (["ok/ok@1000"], pm "text, /x, x/, */html, a b/c, a/b/c, (a)/b, , ok/ok")
      val () = checkStringList "parameters without = or without a name are skipped"
                 (["a/b;x=[1]@1000"], pm "a/b;flag;=v;x=1")
      val () = checkStringList "unclosed quote runs to the end"
                 (["a/b;t=[x, c/d]@1000"], pm "a/b;t=\"x, c/d")
      val () = checkStringList "empty" ([], pm "")
      val () = checkBool "the q of a range is thousandths / 1000"
                 (true, case N.parseMedia "a/b;q=0.8" of
                            [r] => Real.== (#q r, 800.0 / 1000.0)
                          | _ => false)

      val () = section "mediaSpecificity"
      fun sp (range, offer) =
        case N.parseMedia range of
            [r] => optInt (N.mediaSpecificity (r, offer))
          | _ => "parse?"
      val () = checkString "*/* covers anything" ("SOME 0", sp ("*/*", "a/b"))
      val () = checkString "type/*" ("SOME 1", sp ("text/*", "TEXT/csv; header=present"))
      val () = checkString "type/* other type" ("NONE", sp ("text/*", "image/png"))
      val () = checkString "type/* needs the slash" ("NONE", sp ("text/*", "textual/x"))
      val () = checkString "exact" ("SOME 2", sp ("text/csv", "text/csv"))
      val () = checkString "exact, offer has parameters" ("SOME 2", sp ("text/csv", "text/csv;header=present"))
      val () = checkString "exact with one parameter" ("SOME 3", sp ("text/csv;header=present", "text/csv; Header=PRESENT"))
      val () = checkString "exact with two parameters, any order"
                 ("SOME 4", sp ("text/csv;header=present;charset=utf-8", "text/csv;charset=\"UTF-8\";x=1;header=present"))
      val () = checkString "parameter value differs" ("NONE", sp ("text/csv;header=present", "text/csv;header=absent"))
      val () = checkString "parameter missing on the offer" ("NONE", sp ("text/csv;header=present", "text/csv"))
      val () = checkString "other subtype" ("NONE", sp ("text/csv", "text/tsv"))
      val () = checkString "wildcard with a parameter the offer has" ("SOME 1", sp ("text/*;v=2", "text/x;v=2"))
      val () = checkString "wildcard with a parameter the offer lacks" ("NONE", sp ("*/*;v=2", "text/x"))
      val () = checkString "an offer without a slash is covered by */* only" ("SOME 0", sp ("*/*", "weird"))
      val () = checkString "an offer's q is an ordinary parameter" ("SOME 3", sp ("a/b;x=1", "a/b;q=0.1;x=1"))

      val () = section "Accept with parameters (RFC 9110 12.5.1 precedence)"
      val header = "text/*;q=0.3, text/csv;q=0.7, text/csv;header=present, text/csv;header=absent;q=0.4, */*;q=0.5"
      val offers = [ "text/csv;header=absent", "text/markdown", "image/webp", "text/csv"
                   , "text/csv;header=present", "text/csv;header=other" ]
      val () = checkStringList "each offer takes the q of its most specific range"
                 ([ "text/csv;header=present@1000", "text/csv@700", "text/csv;header=other@700"
                  , "image/webp@500", "text/csv;header=absent@400", "text/markdown@300" ]
                 , showRank (N.rankMediaParams { header = SOME header, offers = offers }))
      fun amp (h, offs) = optStr (N.acceptMediaParams { header = h, offers = offs })
      val () = checkString "the best of them" ("SOME text/csv;header=present", amp (SOME header, offers))
      val () = checkString "without that offer" ("SOME text/csv", amp (SOME header, List.filter (fn s => s <> "text/csv;header=present") offers))
      val () = checkString "an offer with a charset matches a bare range"
                 ("SOME text/html; charset=utf-8", amp (SOME "text/html", ["text/html; charset=utf-8"]))
      val () = checkString "acceptMedia compares whole strings there"
                 ("NONE", optStr (N.acceptMedia { header = "text/html", offers = ["text/html; charset=utf-8"] }))
      val () = checkString "a parameter range excluded with q=0"
                 ("SOME a/b;v=1", amp (SOME "a/b, a/b;v=2;q=0", ["a/b;v=2", "a/b;v=1"]))
      val () = checkString "more parameters are more specific"
                 ("SOME a/b;v=1", amp (SOME "a/b;v=1;w=2;q=0.1, a/b;v=1;q=0.9, a/b;q=0.5", ["a/b;w=2;v=1", "a/b;v=1"]))
      val () = checkString "equal specificity takes the higher q"
                 ("SOME a/b", amp (SOME "a/b;q=0.2, c/d;q=0.5, a/b;q=0.8", ["c/d", "a/b"]))
      val () = checkString "tie goes to the earlier offer"
                 ("SOME c/d", amp (SOME "a/b;q=0.5, c/d;q=0.5", ["c/d", "a/b"]))
      val () = checkString "absent header -> first offer" ("SOME a/b", amp (NONE, ["a/b", "c/d"]))
      val () = checkString "empty header -> first offer" ("SOME a/b", amp (SOME "", ["a/b", "c/d"]))
      val () = checkString "a header of dropped elements only -> first offer"
                 ("SOME a/b", amp (SOME "c/d;q=oops", ["a/b", "c/d"]))
      val () = checkString "a dropped element does not count"
                 ("SOME a/b", amp (SOME "c/d;q=oops, a/b;q=0.1", ["c/d", "a/b"]))
      val () = checkString "nothing acceptable" ("NONE", amp (SOME "x/y", ["a/b"]))
      val () = checkString "all q=0" ("NONE", amp (SOME "*/*;q=0", ["a/b"]))
      val () = checkString "no offers" ("NONE", amp (SOME "*/*", []))
      val () = checkStringList "rank: absent header" (["a/b@1000", "c/d@1000"],
                 showRank (N.rankMediaParams { header = NONE, offers = ["a/b", "c/d"] }))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* Extended filtering again, written from the steps of RFC 4647 3.3.2 on
     vectors and positions, to check LangRange.matchesExtended against. *)
  fun modelExtended (range, tag) =
    let
      val r = Vector.fromList (String.fields (fn c => c = #"-") (lowerStr range))
      val t = Vector.fromList (String.fields (fn c => c = #"-") (lowerStr tag))
      val nr = Vector.length r
      val nt = Vector.length t
      fun step (i, j) =
        if i >= nr then true
        else if Vector.sub (r, i) = "*" then step (i + 1, j)
        else if j >= nt then false
        else if Vector.sub (r, i) = Vector.sub (t, j) then step (i + 1, j + 1)
        else if String.size (Vector.sub (t, j)) = 1 then false
        else step (i, j + 1)
    in
      Vector.sub (r, 0) <> ""
      andalso (Vector.sub (r, 0) = "*" orelse Vector.sub (r, 0) = Vector.sub (t, 0))
      andalso step (1, 1)
    end

  val subtagAlphabet = ["sl", "it", "latn", "cyrl", "x", "a", "1994", "rozaj", "*", "si"]

  fun randomTag wild =
    String.concatWith "-"
      (tabulate (1 + next 4, fn _ =>
         let val s = pick subtagAlphabet
         in if s = "*" andalso not wild then "sl" else s
         end))

  fun languages () =
    let
      val () = section "basic filtering (RFC 4647 3.3.1)"
      fun b p = L.matchesBasic p
      val () = checkBool "equal" (true, b ("sl-IT", "sl-it"))
      val () = checkBool "prefix before a hyphen" (true, b ("sl", "sl-Latn-IT"))
      val () = checkBool "prefix inside a subtag" (false, b ("sl", "slv"))
      val () = checkBool "range longer than tag" (false, b ("sl-IT", "sl"))
      val () = checkBool "wildcard" (true, b ("*", "anything"))
      val () = checkBool "empty range" (false, b ("", ""))
      val () = checkBool "skips nothing" (false, b ("sl-IT", "sl-Latn-IT"))
      val tags = ["sl", "SL-IT", "sl-Latn-IT", "it", "it-SI", "hr", "sl-Latn-IT-rozaj", "sl-x-IT"]
      val () = checkStringList "filterBasic: by range, then tag order"
                 (["it", "it-SI", "sl-Latn-IT", "sl-Latn-IT-rozaj"], L.filterBasic ["it", "sl-latn"] tags)
      val () = checkStringList "filterBasic: each tag once"
                 (["SL-IT", "sl", "sl-Latn-IT", "sl-Latn-IT-rozaj", "sl-x-IT"], L.filterBasic ["sl-it", "sl", "SL"] tags)
      val () = checkStringList "filterBasic: * takes the rest"
                 (["hr", "sl", "SL-IT", "sl-Latn-IT", "it", "it-SI", "sl-Latn-IT-rozaj", "sl-x-IT"], L.filterBasic ["hr", "*"] tags)
      val () = checkStringList "filterBasic: no ranges" ([], L.filterBasic [] tags)
      val () = checkStringList "filterBasic: no tags" ([], L.filterBasic ["sl"] [])
      val () = checkStringList "filterBasic: duplicate tags are separate entries"
                 (["hr", "hr"], L.filterBasic ["hr"] ["hr", "sl", "hr"])

      val () = section "extended filtering (RFC 4647 3.3.2)"
      fun e p = L.matchesExtended p
      val yes = ["sl-IT", "sl-it", "sl-Latn-IT", "sl-Cyrl-IT", "sl-IT-x-note", "sl-Latn-IT-1994", "sl-Latn-IT-rozaj", "SL-rozaj-IT"]
      val no = ["sl", "sl-x-IT", "sl-Latn", "it-IT", "sl-a-IT", "sl-ITA", "slv-IT"]
      val () = checkInt "sl-*-IT matches" (List.length yes, List.length (List.filter (fn t => e ("sl-*-IT", t)) yes))
      val () = checkInt "sl-IT matches the same" (List.length yes, List.length (List.filter (fn t => e ("sl-IT", t)) yes))
      val () = checkInt "sl-*-IT does not match" (0, List.length (List.filter (fn t => e ("sl-*-IT", t)) no))
      val () = checkBool "leading wildcard" (true, e ("*-IT", "sl-Latn-IT"))
      val () = checkBool "leading wildcard, subtag absent" (false, e ("*-IT", "sl-Latn"))
      val () = checkBool "lone wildcard" (true, e ("*", "sl-x-anything"))
      val () = checkBool "trailing wildcard adds nothing" (true, e ("sl-*", "sl"))
      val () = checkBool "order matters" (false, e ("sl-IT-Latn", "sl-Latn-IT"))
      val () = checkBool "a subtag is used once" (false, e ("sl-IT-IT", "sl-Latn-IT"))
      val () = checkBool "empty range" (false, e ("", "sl"))
      val () = checkBool "empty range, empty tag" (false, e ("", ""))
      val () = checkStringList "filterExtended"
                 (["SL-IT", "sl-Latn-IT", "sl-Latn-IT-rozaj", "it", "it-SI"], L.filterExtended ["sl-*-it", "it"] tags)
      val () = checkStringList "filterExtended: wildcard first subtag"
                 (["it-SI"], L.filterExtended ["*-si"] tags)
      val () = reseed 0wxBEEF0001
      fun agree _ =
        let val r = randomTag true val t = randomTag false
        in L.matchesExtended (r, t) = modelExtended (r, t)
        end
      val () = checkInt "agrees with a second implementation on 20000 pairs"
                 (20000, List.length (List.filter agree (tabulate (20000, fn i => i))))
      val () = reseed 0wxBEEF0001
      val () = checkBool "and those pairs include matches and non-matches"
                 (true, let val rs = tabulate (20000, fn _ => let val r = randomTag true val t = randomTag false in L.matchesExtended (r, t) end)
                            val k = List.length (List.filter (fn x => x) rs)
                        in k > 500 andalso k < 19500 end)
      fun basicImpliesExtended _ =
        let val r = randomTag false val t = randomTag false
        in not (L.matchesBasic (r, t)) orelse L.matchesExtended (r, t)
        end
      val () = checkInt "a basic match is an extended match, 20000 pairs"
                 (20000, List.length (List.filter basicImpliesExtended (tabulate (20000, fn i => i))))

      val () = section "lookup (RFC 4647 3.4)"
      val () = checkStringList "truncations drop the last subtag"
                 (["sl-latn-it-rozaj", "sl-latn-it", "sl-latn", "sl"], L.truncations "sl-Latn-IT-rozaj")
      val () = checkStringList "a single-character subtag goes with its successor"
                 (["sl-latn-it-x-one-two", "sl-latn-it-x-one", "sl-latn-it", "sl-latn", "sl"], L.truncations "sl-Latn-IT-x-one-two")
      val () = checkStringList "several singletons in a row"
                 (["sl-a-b-cc", "sl"], L.truncations "sl-a-b-cc")
      val () = checkStringList "private use only" (["x-one"], L.truncations "x-one")
      val () = checkStringList "one subtag" (["sl"], L.truncations "SL")
      val () = checkStringList "one character" (["x"], L.truncations "x")
      val () = checkStringList "empty" ([], L.truncations "")
      fun lk (ranges, tgs, d) = optStr (L.lookup { ranges = ranges, tags = tgs, default = d })
      val () = checkString "exact tag, as the caller wrote it"
                 ("SOME SL-IT", lk (["sl-it"], tags, NONE))
      val () = checkString "falls back by truncation"
                 ("SOME sl-Latn-IT", lk (["sl-Latn-IT-1994-x-abc"], tags, NONE))
      val () = checkString "down to the language"
                 ("SOME sl", lk (["sl-Cyrl-RS"], tags, NONE))
      val () = checkString "a range never finds a longer tag"
                 ("SOME und", lk (["it-SI-x-a", "hr-HR"], ["it-SI-x-a-b", "sl"], SOME "und"))
      val () = checkString "the first range is tried to the end before the second"
                 ("SOME sl", lk (["sl-Cyrl", "it-SI"], tags, NONE))
      val () = checkString "second range when the first finds nothing"
                 ("SOME it-SI", lk (["de-CH", "it-SI"], tags, NONE))
      val () = checkString "the wildcard range is skipped"
                 ("SOME hr", lk (["*", "hr"], tags, NONE))
      val () = checkString "only a wildcard -> default" ("SOME d", lk (["*"], tags, SOME "d"))
      val () = checkString "the wildcard range does not even find a tag spelled *"
                 ("SOME d", lk (["*"], ["*", "sl"], SOME "d"))
      val () = checkString "default when nothing matches" ("SOME fallback", lk (["de"], tags, SOME "fallback"))
      val () = checkString "no default" ("NONE", lk (["de"], tags, NONE))
      val () = checkString "no ranges" ("SOME d", lk ([], tags, SOME "d"))
      val () = checkString "no tags" ("SOME d", lk (["sl"], [], SOME "d"))
      val () = checkString "the earliest of equal tags"
                 ("SOME Sl", lk (["sl"], ["it", "Sl", "sl", "SL"], NONE))
      val () = checkString "the singleton is not a stopping point"
                 ("SOME d", lk (["sl-x-one"], ["sl-x"], SOME "d"))

      (* lookup again, by walking truncations and scanning the tags *)
      fun modelLookup (ranges, tgs, d) =
        let
          fun first key = List.find (fn t => lowerStr t = key) tgs
          fun tryRange r =
            if r = "*" then NONE
            else List.foldl (fn (key, found) => case found of SOME _ => found | NONE => first key)
                   NONE (L.truncations r)
          fun go [] = d
            | go (r :: rs) = (case tryRange r of SOME t => SOME t | NONE => go rs)
        in
          go ranges
        end
      val () = reseed 0wx00C0FFEE
      fun caseMix s = if next 3 = 0 then String.map Char.toUpper s else s
      fun lookupAgrees _ =
        let
          val tgs = tabulate (next 8, fn _ => caseMix (randomTag false))
          val ranges = tabulate (next 4, fn _ => caseMix (randomTag true))
          val d = if next 2 = 0 then NONE else SOME "dflt"
        in
          L.lookup { ranges = ranges, tags = tgs, default = d } = modelLookup (ranges, tgs, d)
        end
      val () = checkInt "agrees with a scan over truncations on 20000 cases"
                 (20000, List.length (List.filter lookupAgrees (tabulate (20000, fn i => i))))
      val () = reseed 0wx00C0FFEE
      val () = checkBool "and those cases find a tag often enough"
                 (true, let val k = List.length (List.filter (fn x => x)
                                      (tabulate (20000, fn _ =>
                                         let val tgs = tabulate (next 8, fn _ => caseMix (randomTag false))
                                             val ranges = tabulate (next 4, fn _ => caseMix (randomTag true))
                                             val _ = next 2
                                         in Option.isSome (L.lookup { ranges = ranges, tags = tgs, default = NONE }) end)))
                        in k > 1000 andalso k < 19000 end)

      fun filterAgrees _ =
        let
          val tgs = tabulate (next 8, fn _ => caseMix (randomTag false))
          val ranges = tabulate (next 4, fn _ => caseMix (randomTag true))
          fun model matches =
            let
              fun go ([], _, acc) = List.rev acc
                | go (r :: rs, left, acc) =
                    let val (hit, miss) = List.partition (fn (_, t) => matches (r, t)) left
                    in go (rs, miss, List.revAppend (hit, acc))
                    end
              val numbered = ListPair.zip (tabulate (List.length tgs, fn i => i), tgs)
            in
              List.map #2 (go (ranges, numbered, []))
            end
        in
          L.filterBasic ranges tgs = model L.matchesBasic
          andalso L.filterExtended ranges tgs = model L.matchesExtended
        end
      val () = checkInt "the filters agree with a partition model on 5000 cases"
                 (5000, List.length (List.filter filterAgrees (tabulate (5000, fn i => i))))

      val () = section "acceptLanguageLookup"
      fun al (h, offers, d) = optStr (L.acceptLanguageLookup { header = h, offers = offers, default = d })
      val () = checkString "acceptLanguage filters: a longer range finds no shorter offer"
                 ("NONE", optStr (N.acceptLanguage { header = "sl-IT", offers = ["sl"] }))
      val () = checkString "lookup truncates instead"
                 ("SOME sl", al (SOME "sl-IT", ["it", "sl"], NONE))
      val () = checkString "ranges are tried in descending q"
                 ("SOME it", al (SOME "sl-IT;q=0.5, it-SI;q=0.9", ["sl", "it"], NONE))
      val () = checkString "written order among equal q"
                 ("SOME sl", al (SOME "sl-IT;q=0.5, it-SI;q=0.5", ["it", "sl"], NONE))
      val () = checkString "q=0 ranges are not looked up"
                 ("SOME und", al (SOME "sl;q=0, hr;q=0", ["sl", "hr"], SOME "und"))
      val () = checkString "absent header -> default" ("SOME und", al (NONE, ["sl"], SOME "und"))
      val () = checkString "absent header, no default" ("NONE", al (NONE, ["sl"], NONE))
      val () = checkString "empty header -> default" ("SOME und", al (SOME "", ["sl"], SOME "und"))
      val () = checkString "nothing found -> default" ("SOME und", al (SOME "de-CH, fr", ["sl"], SOME "und"))
      val () = checkString "* alone -> default" ("SOME und", al (SOME "*", ["sl"], SOME "und"))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun httpHeaders () =
    let
      val () = section "from sml-http headers"
      val hs = Headers.fromList
                 [ ("Host", "example.test")
                 , ("ACCEPT", "text/html;q=0.5")
                 , ("Accept-Encoding", "")
                 , ("accept", "application/json; q=0.9, text/html;level=2;q=0.95")
                 , ("Accept-Language", "sl-IT, it;q=0.4") ]
      val none = Headers.fromList [("Host", "example.test")]
      val () = checkString "field joins repeated lines"
                 ("SOME text/html;q=0.5, application/json; q=0.9, text/html;level=2;q=0.95"
                 , optStr (NegotiateHttp.field hs "Accept"))
      val () = checkString "field: present and empty" ("SOME ", optStr (NegotiateHttp.field hs "accept-encoding"))
      val () = checkString "field: absent" ("NONE", optStr (NegotiateHttp.field none "accept"))
      val () = checkString "mediaOf reads both lines"
                 ("SOME application/json", optStr (NegotiateHttp.mediaOf hs ["image/png", "application/json"]))
      val () = checkString "mediaOf drops the level parameter"
                 ("SOME text/html", optStr (NegotiateHttp.mediaOf hs ["text/html", "application/json"]))
      val () = checkString "mediaParamsOf keeps it"
                 ("SOME application/json", optStr (NegotiateHttp.mediaParamsOf hs ["text/html", "application/json"]))
      val () = checkString "mediaParamsOf with the matching offer"
                 ("SOME text/html;level=2", optStr (NegotiateHttp.mediaParamsOf hs ["text/html", "application/json", "text/html;level=2"]))
      val () = checkString "encodingOf: an empty field leaves identity"
                 ("SOME identity", optStr (NegotiateHttp.encodingOf hs ["gzip", "identity"]))
      val () = checkString "encodingOf: an absent field is no preference"
                 ("SOME gzip", optStr (NegotiateHttp.encodingOf none ["gzip", "identity"]))
      val () = checkString "languageOf filters"
                 ("SOME it", optStr (NegotiateHttp.languageOf hs ["sl", "it"]))
      val () = checkString "languageLookupOf truncates"
                 ("SOME sl", optStr (NegotiateHttp.languageLookupOf hs { offers = ["it", "sl"], default = NONE }))
      val () = checkString "mediaOf: absent" ("SOME a/b", optStr (NegotiateHttp.mediaOf none ["a/b"]))
      val () = checkString "mediaParamsOf: absent" ("SOME a/b", optStr (NegotiateHttp.mediaParamsOf none ["a/b"]))
      val () = checkString "languageOf: absent" ("SOME sl", optStr (NegotiateHttp.languageOf none ["sl"]))
      val () = checkString "languageLookupOf: absent"
                 ("SOME und", optStr (NegotiateHttp.languageLookupOf none { offers = ["sl"], default = SOME "und" }))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* Every new function on one input; true when none of them raised. *)
  fun survives s =
    let
      val offers = ["a/b", s, "identity", "sl-IT"]
      val h = SOME s
    in
      total (fn () => N.parseQ s)
      andalso total (fn () => N.parseStrict s)
      andalso total (fn () => N.toString (N.parse s))
      andalso total (fn () => N.sortByQ (N.parse s))
      andalso total (fn () => N.parseMedia s)
      andalso total (fn () => List.map (fn r => N.mediaSpecificity (r, s)) (N.parseMedia s))
      andalso total (fn () => N.acceptMediaParams { header = h, offers = offers })
      andalso total (fn () => N.rankMediaParams { header = h, offers = offers })
      andalso total (fn () => N.acceptMediaOpt { header = h, offers = offers })
      andalso total (fn () => N.acceptLanguageOpt { header = h, offers = offers })
      andalso total (fn () => N.rankMedia { header = h, offers = offers })
      andalso total (fn () => N.rankEncoding { header = h, offers = offers })
      andalso total (fn () => N.rankLanguage { header = h, offers = offers })
      andalso total (fn () => L.matchesBasic (s, s))
      andalso total (fn () => L.matchesExtended (s, "sl-" ^ s))
      andalso total (fn () => L.filterBasic [s, "sl"] offers)
      andalso total (fn () => L.filterExtended [s, "*-" ^ s] offers)
      andalso total (fn () => L.truncations s)
      andalso total (fn () => L.lookup { ranges = [s], tags = offers, default = NONE })
      andalso total (fn () => L.acceptLanguageLookup { header = h, offers = offers, default = NONE })
    end

  val nasty = [ "\"", "\\", ",", ";", "=", "q", "Q", "*", "/", "-", ".", "0", "1", "9", " ", "\t"
              , "\n", "\000", "\255", "a", "x", "e", "n", "+", "~" ]

  fun hostile () =
    let
      val () = section "hostile input"
      val bytes = tabulate (256, fn i => String.str (Char.chr i))
      fun around c = [c, "a/b;x=" ^ c ^ ", " ^ c ^ ";q=" ^ c, "a;q=0." ^ c, c ^ "/" ^ c ^ ";" ^ c ^ "=" ^ c, "sl-" ^ c ^ "-it"]
      val () = checkInt "every byte in five positions, twenty functions, no exception"
                 (256, List.length (List.filter (fn c => List.all survives (around c)) bytes))
      val () = reseed 0wx0BADF00D
      fun soup _ = String.concat (tabulate (next 24, fn _ => pick nasty))
      val soups = tabulate (4000, soup)
      val () = checkInt "4000 generated strings, no exception"
                 (4000, List.length (List.filter survives soups))
      (* where the strict parser accepts, the tolerant one reads the same *)
      fun strictImpliesSame s =
        case N.parseStrict s of
            NONE => true
          | SOME es => showEntries es = showEntries (N.parse s)
      val () = checkInt "parseStrict never disagrees with parse on them"
                 (4000, List.length (List.filter strictImpliesSame soups))
      val () = checkBool "and it accepts some and rejects some"
                 (true, let val k = List.length (List.filter (fn s => Option.isSome (N.parseStrict s)) soups)
                        in k > 100 andalso k < 3900 end)
      (* a chosen offer is always one of the offers; the ranking's head is the choice *)
      fun consistent s =
        let
          val offers = ["a/b", "x/x;q=1", "identity", "n-n", "e"]
          val h = SOME s
          fun head [] = NONE | head ((off, _) :: _) = SOME off
          fun member NONE = true | member (SOME off) = List.exists (fn o' => o' = off) offers
          val mp = N.acceptMediaParams { header = h, offers = offers }
        in
          member mp
          andalso head (N.rankMediaParams { header = h, offers = offers }) = mp
          andalso head (N.rankMedia { header = h, offers = offers }) = N.acceptMediaOpt { header = h, offers = offers }
          andalso head (N.rankEncoding { header = h, offers = offers }) = N.acceptEncodingOpt { header = h, offers = offers }
          andalso head (N.rankLanguage { header = h, offers = offers }) = N.acceptLanguageOpt { header = h, offers = offers }
        end
      val () = checkInt "rankings start with the accepted offer on them"
                 (4000, List.length (List.filter consistent soups))
      val () = checkBool "a very long weight does not overflow"
                 (true, List.map showRange (N.parseMedia ("a/b;q=" ^ String.concat (tabulate (400, fn _ => "9")) ^ ", c/d;q=0." ^ String.concat (tabulate (400, fn _ => "9"))))
                        = ["a/b@1000", "c/d@999"])
      val () = checkString "nor in the strict scanner" ("NONE", optInt (N.parseQ ("0." ^ String.concat (tabulate (400, fn _ => "9")))))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  fun scale () =
    let
      val () = section "large inputs (100000 elements)"
      val n = 100000
      val idx = tabulate (n, fn i => i)
      fun name i = "t" ^ Int.toString i
      (* a header of n elements *)
      val bigHeader =
        String.concatWith ", " (List.map (fn i => "app/" ^ name i ^ ";q=0." ^ pad3 (i mod 1000)) idx)
      val strict = N.parseStrict bigHeader
      val () = checkInt "parseStrict" (n, case strict of SOME es => List.length es | NONE => ~1)
      val es = Option.getOpt (strict, [])
      val () = checkInt "toString then parseStrict"
                 (n, case N.parseStrict (N.toString es) of
                         SOME es' => List.length (List.filter (fn (a, b) => #value a = #value b andalso N.qMilli a = N.qMilli b)
                                                    (ListPair.zip (es, es')))
                       | NONE => ~1)
      val sorted = N.sortByQ es
      val () = checkStringList "sortByQ: first and last"
                 (["app/t999@999", "app/t99000@0"], showEntries [hd sorted, List.last sorted])
      val () = checkInt "sortByQ keeps every entry" (n, List.length sorted)
      val ranges = N.parseMedia bigHeader
      val () = checkInt "parseMedia" (n, List.length ranges)
      val () = checkString "acceptMediaParams over a long header"
                 ("SOME app/t77999", optStr (N.acceptMediaParams { header = SOME bigHeader, offers = ["app/t5", "app/t77999", "app/t1999", "zz/zz"] }))
      (* n offers against a short header *)
      val manyOffers = List.map (fn i => "img/" ^ name i ^ (if i mod 2 = 0 then ";v=1" else "")) idx
      val short = SOME "img/*;q=0.2, img/t99999;q=0.9, img/*;v=1;q=0.6, img/t4;v=1;q=0"
      val ranked = N.rankMediaParams { header = short, offers = manyOffers }
      val () = checkInt "rankMediaParams over many offers" (n - 1, List.length ranked)
      val () = checkStringList "its first two and last"
                 (["img/t99999@900", "img/t0;v=1@600", "img/t99997@200"]
                 , showRank [hd ranked, List.nth (ranked, 1), List.last ranked])
      val () = checkString "acceptMediaParams over many offers"
                 ("SOME img/t99999", optStr (N.acceptMediaParams { header = short, offers = manyOffers }))
      val plainOffers = List.map (fn i => "img/" ^ name i) idx
      val rankedPlain = N.rankMedia { header = SOME "img/*;q=0.2, img/t99999;q=0.9, img/t0;q=0", offers = plainOffers }
      val () = checkStringList "rankMedia over many offers"
                 (["99999", "img/t99999@900", "img/t1@200"]
                 , [Int.toString (List.length rankedPlain)] @ showRank [hd rankedPlain, List.nth (rankedPlain, 1)])
      val () = checkInt "rankEncoding over many offers"
                 (n, List.length (N.rankEncoding { header = SOME "*;q=0.5", offers = plainOffers }))
      (* language tags *)
      val tags = List.map (fn i => "l" ^ Int.toString (i mod 50000) ^ "-R" ^ Int.toString (i div 50000)) idx
      val wanted = List.map (fn i => "L" ^ Int.toString (i * 7) ^ "-r1-x-extra") (tabulate (2000, fn i => i))
      val () = checkString "lookup among many tags, many ranges"
                 ("SOME l13993-R1", optStr (L.lookup { ranges = ["zz-zz", "l13993-r2", "l13993-r1-variant"] @ wanted, tags = tags, default = NONE }))
      val () = checkString "lookup that exhausts 2000 ranges"
                 ("SOME none", optStr (L.lookup { ranges = List.map (fn r => "q" ^ r) wanted, tags = tags, default = SOME "none" }))
      val singles = String.concatWith "-" (tabulate (n, fn _ => "a"))
      val () = checkString "a range of 100000 one-letter subtags"
                 ("SOME d", optStr (L.lookup { ranges = [singles], tags = tags, default = SOME "d" }))
      val longRange = "l7-r1-" ^ String.concatWith "-" (tabulate (n, fn i => "v" ^ Int.toString (i mod 10)))
      val () = checkString "a range of 100000 subtags truncates to its tag"
                 ("SOME l7-R1", optStr (L.lookup { ranges = [longRange], tags = tags, default = NONE }))
      val () = checkInt "filterBasic over many tags"
                 (3, List.length (L.filterBasic ["l7", "l49999-r1", "nope"] tags))
      val () = checkInt "filterExtended over many tags"
                 (50000, List.length (L.filterExtended ["*-r1"] tags))
      val () = checkBool "matchesExtended on 100000 subtags"
                 (true, L.matchesExtended ("l7-*-v9", longRange))
      val langHeader = String.concatWith ", " (List.map (fn i => "l" ^ Int.toString i ^ "-r1-zz;q=0." ^ pad3 (i mod 1000)) (tabulate (20000, fn i => 60000 + i))) ^ ", l123-r0-zz;q=0.001"
      val () = checkString "acceptLanguageLookup over a long header"
                 ("SOME l123-R0", optStr (L.acceptLanguageLookup { header = SOME langHeader, offers = tags, default = NONE }))
    in
      ()
    end

  (* ------------------------------------------------------------------ *)
  (* Cases found by review: a q on a half thousandth, a q below 0.001 next to
     a default identity, and lookup with one very long range and tag. *)
  fun reviewCases () =
    let
      val () = section "qMilli on a half thousandth (same on every compiler)"
      fun qm h = List.map N.qMilli (N.parse h)
      val () = checkIntList "a half goes up"
                 ([1, 3, 515], qm "a;q=0.0005, b;q=0.0025, c;q=0.5145")
      val () = checkIntList "even and odd neighbours alike"
                 ([5, 6, 7, 8, 1000], qm "a;q=0.0045, b;q=0.0055, c;q=0.0065, d;q=0.0075, e;q=0.9995")
      val () = checkIntList "just under and just over a half"
                 ([0, 1, 2, 3, 124, 125], qm "a;q=0.00049, b;q=0.00051, c;q=0.00249, d;q=0.00251, e;q=0.12449, f;q=0.12451")
      val () = checkIntList "from a real, not a header"
                 ([1, 3, 0, 1000], List.map milli [0.0005, 0.0025, 0.0004, 0.9996])
      val () = checkString "toString uses the same rule"
                 ("a;q=0.001, b;q=0.003, c;q=0.515, d;q=0"
                 , N.toString (N.parse "a;q=0.0005, b;q=0.0025, c;q=0.5145, d;q=0.0004"))
      (* q = 0.ddd5 for ddd = 000 .. 999. In IEEE doubles 988 of the products
         q * 1000.0 are exactly ddd.5 and go up; the other 12 fall just short
         and stay. The totals were worked out apart from this library. *)
      val halves = tabulate (1000, fn m => (m, hd (qm ("x;q=0." ^ pad3 m ^ "5"))))
      val () = checkInt "every 0.ddd5: how many go up"
                 (988, List.length (List.filter (fn (m, r) => r = m + 1) halves))
      val () = checkInt "every 0.ddd5: the rest stay"
                 (12, List.length (List.filter (fn (m, r) => r = m) halves))
      val () = checkInt "every 0.ddd5: sum" (500488, List.foldl (fn ((_, r), s) => r + s) 0 halves)
      val () = checkBool "0.ddd5 through toString and back"
                 (true, List.all (fn (m, r) =>
                                    qm (N.toString (N.parse ("x;q=0." ^ pad3 m ^ "5"))) = [r])
                          halves)

      val () = section "rankEncoding: a default identity never outranks a listed coding"
      fun re (h, offers) = N.rankEncoding { header = SOME h, offers = offers }
      fun descending ((_, a : real) :: (rest as (_, b) :: _)) = a >= b andalso descending rest
        | descending _ = true
      fun positive ps = List.all (fn (_, q : real) => q > 0.0 andalso q <= 1.0) ps
      (* weights in millionths; none of these is near a half *)
      fun qs ps = List.map (fn (_, q) => Real.floor (q * 1000000.0 + 0.5)) ps
      val tiny = re ("gzip;q=0.0005", ["identity", "gzip"])
      val () = checkStringList "q below 0.001: order" (["gzip", "identity"], List.map #1 tiny)
      val () = checkIntList "q below 0.001: identity takes the lower weight"
                 ([500, 500], qs tiny)
      val () = checkBool "q below 0.001: descending" (true, descending tiny)
      val mixed = re ("gzip;q=0.0005, br;q=0.5, zstd;q=0.0001", ["identity", "gzip", "zstd", "br", "IDENTITY"])
      val () = checkStringList "several tiny weights: order"
                 (["br", "gzip", "zstd", "identity", "IDENTITY"], List.map #1 mixed)
      val () = checkIntList "several tiny weights: the lowest listed q is used"
                 ([500000, 500, 100, 100, 100], qs mixed)
      val () = checkIntList "ordinary weights keep the nominal 0.001"
                 ([600000, 1000], qs (re ("gzip;q=0.6", ["identity", "gzip"])))
      val () = checkIntList "a listed q of exactly 0.001"
                 ([1000, 1000], qs (re ("gzip;q=0.001", ["identity", "gzip"])))
      val () = checkIntList "identity alone"
                 ([1000], qs (re ("gzip;q=0.0005", ["identity"])))
      val () = checkIntList "a listed identity keeps its own tiny q"
                 ([600, 200], qs (re ("identity;q=0.0002, gzip;q=0.0006", ["identity", "gzip"])))
      val () = reseed 0wx51F0A7C3
      val weights = ["0", "0.00001", "0.0002", "0.0005", "0.0009", "0.001", "0.002", "0.4", "1", "1e-9", "0.00000000000000000001"]
      val codings = ["gzip", "br", "zstd", "deflate", "identity", "*"]
      fun randomHeader () =
        String.concatWith ", "
          (tabulate (1 + next 4, fn _ => pick codings ^ ";q=" ^ pick weights))
      val offers = ["identity", "gzip", "br", "Identity", "zstd", "deflate"]
      val cases = tabulate (4000, fn _ => randomHeader ())
      val () = checkInt "4000 headers with tiny weights: descending, q in (0,1]"
                 (4000, List.length (List.filter (fn h => let val r = re (h, offers)
                                                          in descending r andalso positive r end) cases))
      val () = checkInt "4000 headers with tiny weights: head is acceptEncodingOpt"
                 (4000, List.length
                          (List.filter
                             (fn h => (case re (h, offers) of [] => NONE | (off, _) :: _ => SOME off)
                                      = N.acceptEncodingOpt { header = SOME h, offers = offers })
                             cases))

      val () = section "lookup: one long range against long tags"
      val n = 100000
      val long = String.concatWith "-" (tabulate (n, fn i => if i mod 2 = 0 then "ab" else "cd"))
      fun lk (ranges, tgs) = optStr (L.lookup { ranges = ranges, tags = tgs, default = SOME "dflt" })
      val () = checkString "100000 subtags, the only tag one subtag longer"
                 ("SOME dflt", lk ([long], [long ^ "-zz"]))
      val () = checkString "100000 subtags, the tag differs in its last character"
                 ("SOME dflt", lk ([long], [String.substring (long, 0, String.size long - 1) ^ "x"]))
      val () = checkBool "100000 subtags, the tag is the range in capitals"
                 (true, L.lookup { ranges = [long], tags = [String.map Char.toUpper long], default = NONE }
                        = SOME (String.map Char.toUpper long))
      val half = String.substring (long, 0, 3 * (n div 2) - 1)
      val () = checkBool "100000 subtags, the tag is the first half"
                 (true, L.lookup { ranges = [long], tags = ["ab-cd-zz", half ^ "-zz", half, "ab"], default = NONE }
                        = SOME half)
      val () = checkString "tag lengths that no truncation has are passed over"
                 ("SOME aa-bbb", lk (["aa-bbb-c-dddd-ee"], ["aa-bbb-c", "aa-bbb-c-ddd", "aa-bb", "aa-bbb-", "aa-bbb", "aa"]))
      val () = checkString "the longest truncation with a tag of its length wins"
                 ("SOME aa-bbb-c-dddd", lk (["aa-bbb-c-dddd-ee"], ["aa", "aa-bbb", "aa-bbb-c-dddd", "xx-bbb-c-dddd-ee"]))
      val () = checkString "a same-length tag that is not the truncation"
                 ("SOME aa", lk (["aa-bbb-c-dddd-ee"], ["aa-bbc", "ab-bbb-c-dddd", "aa"]))
    in
      ()
    end

  fun run () =
    ( optionalHeaders ()
    ; genericSelection ()
    ; qValues ()
    ; strictParsing ()
    ; serialisation ()
    ; exhaustive ()
    ; ranking ()
    ; mediaRanges ()
    ; languages ()
    ; httpHeaders ()
    ; hostile ()
    ; scale ()
    ; reviewCases () )
end
