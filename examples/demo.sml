(* demo.sml - parse a weighted Accept header and run the three RFC 9110
   negotiation helpers. Deterministic: q values are printed with a fixed
   digit count (never Real.toString), with negative zero normalized. *)

structure N = Negotiate

fun normZero (r : real) : real = if Real.== (r, 0.0) then 0.0 else r
fun fmtQ (r : real) : string = Real.fmt (StringCvt.FIX (SOME 1)) (normZero r)

fun showOpt NONE = "(none)"
  | showOpt (SOME s) = s

fun printEntry ({value, q} : N.entry) =
  print ("  " ^ value ^ "  (q=" ^ fmtQ q ^ ")\n")

val () = print "parse \"text/html;q=0.8, application/json, image/*;q=0.5\":\n"
val entries = N.parse "text/html;q=0.8, application/json, image/*;q=0.5"
val () = List.app printEntry entries

val () = print "\nacceptMedia: wildcard preferences vs. server offers:\n"
val mediaChoice =
  N.acceptMedia
    { header = "text/plain;q=0.5, text/*;q=0.8, */*;q=0.1"
    , offers = ["application/json", "text/html", "text/plain"] }
val () = print ("  chosen = " ^ showOpt mediaChoice ^ "\n")

val () = print "\nacceptEncoding: identity implicit unless explicitly q=0:\n"
val encChoiceA =
  N.acceptEncoding { header = "gzip;q=0.5, identity;q=0", offers = ["identity", "gzip"] }
val () = print ("  identity disabled, gzip offered -> " ^ showOpt encChoiceA ^ "\n")
val encChoiceB =
  N.acceptEncoding { header = "deflate;q=0.5, identity;q=0", offers = ["identity"] }
val () = print ("  identity disabled, only identity offered -> "
                ^ showOpt encChoiceB ^ "\n")

val () = print "\nacceptLanguage: RFC 4647 prefix matching (\"en\" ~ \"en-US\"):\n"
val langChoice =
  N.acceptLanguage { header = "en, fr;q=0.5", offers = ["fr-FR", "en-US"] }
val () = print ("  chosen = " ^ showOpt langChoice ^ "\n")

(* ---- additions: parameters, ranking, strict parsing, RFC 4647 lookup ---- *)

fun milli (q : real) : string = Int.toString (N.qMilli { value = "", q = q })

val () = print "\nacceptMediaParams: media-type parameters take part:\n"
val accept = "text/*;q=0.3, text/csv;q=0.7, text/csv;header=present, */*;q=0.5"
val variants = ["image/webp", "text/markdown", "text/csv", "text/csv;header=present"]
val () = print ("  chosen = "
                ^ showOpt (N.acceptMediaParams { header = SOME accept, offers = variants })
                ^ "\n")
val () =
  List.app (fn (offer, q) => print ("  " ^ milli q ^ "/1000  " ^ offer ^ "\n"))
    (N.rankMediaParams { header = SOME accept, offers = variants })

val () = print "\nrankEncoding: every acceptable coding, best first:\n"
val () =
  List.app (fn (offer, q) => print ("  " ^ milli q ^ "/1000  " ^ offer ^ "\n"))
    (N.rankEncoding { header = SOME "br;q=0.9, gzip, zstd;q=0"
                    , offers = ["identity", "zstd", "br", "gzip"] })

val () = print "\nparseStrict and toString:\n"
fun showStrict h =
  print ("  " ^ h ^ "  ->  "
         ^ (case N.parseStrict h of
                NONE => "(malformed)"
              | SOME es => N.toString es) ^ "\n")
val () = showStrict "EN-gb ; q=0.800 , fr;q=1.0, *;q=0.10"
val () = showStrict "en;q=0.8x"
val () = showStrict "en;q=1.5"

val () = print "\nLangRange: filtering and lookup (RFC 4647):\n"
val tags = ["sl", "sl-Latn-IT", "it-SI", "hr"]
val () = print ("  filterExtended [sl-*-IT] = "
                ^ String.concatWith ", " (LangRange.filterExtended ["sl-*-IT"] tags) ^ "\n")
val () = print ("  truncations sl-Latn-IT-x-note = "
                ^ String.concatWith ", " (LangRange.truncations "sl-Latn-IT-x-note") ^ "\n")
val () = print ("  acceptLanguage       sl-Cyrl-RS -> "
                ^ showOpt (N.acceptLanguage { header = "sl-Cyrl-RS", offers = tags }) ^ "\n")
val () = print ("  acceptLanguageLookup sl-Cyrl-RS -> "
                ^ showOpt (LangRange.acceptLanguageLookup
                             { header = SOME "sl-Cyrl-RS", offers = tags, default = NONE })
                ^ "\n")

val () = print "\nNegotiateHttp: from an sml-http header collection:\n"
val request =
  Headers.fromList [ ("Accept", "text/html;q=0.5"), ("Accept", "application/json")
                   , ("Accept-Encoding", "") ]
val () = print ("  media    = "
                ^ showOpt (NegotiateHttp.mediaOf request ["text/html", "application/json"]) ^ "\n")
val () = print ("  encoding = "
                ^ showOpt (NegotiateHttp.encodingOf request ["gzip", "identity"])
                ^ "  (empty Accept-Encoding: identity only)\n")
val () = print ("  language = "
                ^ showOpt (NegotiateHttp.languageOf request ["hr", "sl"])
                ^ "  (no Accept-Language: first offer)\n")
