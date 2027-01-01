# sml-negotiate

[![CI](https://github.com/sjqtentacles/sml-negotiate/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-negotiate/actions/workflows/ci.yml)

Pure, I/O-free HTTP proactive content negotiation for Standard ML
([RFC 9110 §12.1](https://www.rfc-editor.org/rfc/rfc9110#section-12.1), fields of §12.5). Parses
`Accept`, `Accept-Encoding`, and `Accept-Language` header values into weighted
(q-value) entries and selects the best matching offer from a server's list.

Deterministic; builds and tests identically under **MLton** and **Poly/ML**.
Vendors [`sml-http`](https://github.com/sjqtentacles/sml-http).

## Features

- **`parse`**: a comma-separated weighted list into `{ value, q }` entries
  (whitespace-tolerant, missing `q` defaults to 1.0, clamped to `[0,1]`;
  quoted parameter values may contain commas and semicolons).
- **`best`**: generic highest-q selection with a custom `matches` predicate;
  ties broken by the server's offer order (stable).
- **`acceptMedia`**: media types with `*/*` and `type/*` wildcards.
- **`acceptEncoding`**: with `*` and the implicit `identity` rule (acceptable
  unless explicitly `q=0`). `acceptEncodingOpt` tells an absent header from an empty one.
- **`acceptLanguage`**: RFC 4647 basic prefix matching (`en` matches `en-US`).
- **`acceptMediaOpt`, `acceptLanguageOpt`**: the same with `header : string option`,
  so a caller can pass an absent field as `NONE` (first offer).
- **`bestBy`**: the selection rule itself with a caller-supplied `specificity`
  function (the most specific covering entry sets an offer's q).
- **`rankMedia`, `rankEncoding`, `rankLanguage`**: every acceptable offer with its
  q, best first, stable in offer order; the head is what `accept*Opt` returns.
- **Media-type parameters**: `parseMedia` keeps them (`media_range`),
  `mediaSpecificity` ranks a range against an offer, and `acceptMediaParams` /
  `rankMediaParams` negotiate with them, so `text/html` matches the offer
  `text/html; charset=utf-8` and `text/csv;header=present` outranks `text/csv`.
- **Integer q-values**: `parseQ` is the strict RFC 9110 §12.4.2 `qvalue` in
  thousandths, `qMilli` gives an entry's q in thousandths, `parseStrict` accepts
  a weighted list only if every element is well formed, `toString` writes
  entries back (at most three decimals, `;q=1` left out), `sortByQ` orders them.
- **`LangRange`** (RFC 4647): `matchesBasic` / `filterBasic` (§3.3.1),
  `matchesExtended` / `filterExtended` (§3.3.2, `sl-*-IT` matches `sl-Latn-IT`),
  `truncations` and `lookup` (§3.4), and `acceptLanguageLookup`, which walks an
  Accept-Language value in descending q and falls back `sl-Cyrl-RS` to `sl`.
- **`NegotiateHttp`**: `mediaOf`, `mediaParamsOf`, `encodingOf`, `languageOf`,
  `languageLookupOf` take an sml-http `Headers.headers`, join repeated field
  lines, and keep an absent field distinct from an empty one.

When several entries cover an offer, the `accept*` functions use the `q` of the
most specific one (`text/html` over `text/*` over `*/*`; longest language range;
`*` last), so `text/html;q=0, */*` excludes `text/html`.

`q=0` excludes a candidate. An empty header means "no preference" and yields the
server's first offer. For `Accept-Encoding`, RFC 9110 12.5.3 gives that meaning
only to an absent header, while an empty one asks for no content coding:
`acceptEncodingOpt` makes the difference, with `NONE` yielding the first offer
and `SOME ""` allowing only `identity`.

Two families, on purpose. `parse` and `acceptMedia` are tolerant and compare an
entry with an offer as whole strings: every parameter but `q` is dropped, and a
`q` that is not a number (`q=abc`, `q=`) counts as 1. They behave as they always
have. `parseMedia` and `acceptMediaParams` keep parameters and DROP an element
whose `q` is not a number, so a header made only of such elements is treated as
no preference. `parseStrict` rejects the whole list instead. `rankEncoding`
reports an `identity` offer that is acceptable only by default (no entry covers
it) last, with a nominal q, because RFC 9110 gives it no weight: 0.001, or the
lowest q in the rest of the list when that is smaller, so the q column never
increases. `qMilli` (and so `toString`) rounds `q * 1000.0` to the nearest
integer with a half going up (`q=0.0005` is 1), the same on every compiler.
Parameter values are compared without regard to case. `LangRange` does not
validate tags; `lookup` never returns a tag longer than the range, which is the
opposite of filtering (`acceptLanguage`), where `en` finds `en-US` but `en-US`
does not find `en`.

## API sketch

```sml
type entry = { value : string, q : real }
val parse : string -> entry list
val best  : { matches : string * string -> bool }
            -> entry list -> string list -> string option
val acceptMedia    : { header : string, offers : string list } -> string option
val acceptEncoding : { header : string, offers : string list } -> string option
val acceptEncodingOpt :
      { header : string option, offers : string list } -> string option
val acceptLanguage : { header : string, offers : string list } -> string option

(* additions *)
val acceptMediaOpt    : { header : string option, offers : string list } -> string option
val acceptLanguageOpt : { header : string option, offers : string list } -> string option
val bestBy : { specificity : string * string -> int option }
             -> entry list -> string list -> string option
val parseQ      : string -> int option          (* thousandths, strict *)
val qMilli      : entry -> int
val parseStrict : string -> entry list option
val toString    : entry list -> string
val sortByQ     : entry list -> entry list
val rankMedia    : { header : string option, offers : string list } -> (string * real) list
val rankEncoding : { header : string option, offers : string list } -> (string * real) list
val rankLanguage : { header : string option, offers : string list } -> (string * real) list
type media_range =
  { typ : string, subtype : string, params : (string * string) list, q : real }
val parseMedia        : string -> media_range list
val mediaSpecificity  : media_range * string -> int option
val acceptMediaParams : { header : string option, offers : string list } -> string option
val rankMediaParams   : { header : string option, offers : string list } -> (string * real) list

structure LangRange : sig
  val matchesBasic    : string * string -> bool      (* (range, tag) *)
  val matchesExtended : string * string -> bool
  val filterBasic     : string list -> string list -> string list
  val filterExtended  : string list -> string list -> string list
  val truncations     : string -> string list
  val lookup : { ranges : string list, tags : string list, default : string option }
               -> string option
  val acceptLanguageLookup :
        { header : string option, offers : string list, default : string option }
        -> string option
end

structure NegotiateHttp : sig                        (* negotiate-http.{sig,sml} *)
  val field            : Headers.headers -> string -> string option
  val mediaOf          : Headers.headers -> string list -> string option
  val mediaParamsOf    : Headers.headers -> string list -> string option
  val encodingOf       : Headers.headers -> string list -> string option
  val languageOf       : Headers.headers -> string list -> string option
  val languageLookupOf : Headers.headers
                         -> { offers : string list, default : string option } -> string option
end
```

`Negotiate` and `LangRange` live in `negotiate.{sig,sml}` and use only the Basis
Library. `NegotiateHttp` is the one part that needs sml-http; a build that lists
this library's files itself can leave `negotiate-http.{sig,sml}` out.

## Usage example

```sml
(* json (implicit q=1) beats html (q=0.8) *)
val SOME "application/json" =
  Negotiate.acceptMedia
    { header = "text/html;q=0.8, application/json"
    , offers = ["text/html", "application/json"] }

val SOME "gzip" =
  Negotiate.acceptEncoding { header = "gzip, deflate;q=0.5", offers = ["deflate", "gzip"] }

val SOME "en-US" =
  Negotiate.acceptLanguage { header = "en", offers = ["fr", "en-US"] }

(* parameters: the offer with a charset still matches text/html *)
val SOME "text/html; charset=utf-8" =
  Negotiate.acceptMediaParams
    { header = SOME "text/html", offers = ["text/html; charset=utf-8"] }

(* strict parsing and writing back *)
val SOME es = Negotiate.parseStrict "EN-gb ; q=0.800 , fr;q=1.0"
val "en-gb;q=0.8, fr" = Negotiate.toString es
val NONE = Negotiate.parseQ "1.5"

(* RFC 4647 lookup: fall back from sl-Cyrl-RS to sl *)
val SOME "sl" =
  LangRange.acceptLanguageLookup
    { header = SOME "sl-Cyrl-RS", offers = ["hr", "sl"], default = NONE }

(* straight from request headers *)
val hs = Headers.fromList [("Accept-Encoding", "br;q=0.9, gzip")]
val SOME "gzip" = NegotiateHttp.encodingOf hs ["br", "gzip"]
```

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
parses a weighted Accept header and runs `acceptMedia`, `acceptEncoding`
(showing the implicit `identity` rule overridden by an explicit `q=0`), and
`acceptLanguage` (RFC 4647 prefix matching) against sample server offers, then
the parameter-aware and ranked functions, strict parsing, `LangRange` and
`NegotiateHttp` (output is byte-identical under MLton and Poly/ML):

```
parse "text/html;q=0.8, application/json, image/*;q=0.5":
  text/html  (q=0.8)
  application/json  (q=1.0)
  image/*  (q=0.5)

acceptMedia: wildcard preferences vs. server offers:
  chosen = text/html

acceptEncoding: identity implicit unless explicitly q=0:
  identity disabled, gzip offered -> gzip
  identity disabled, only identity offered -> (none)

acceptLanguage: RFC 4647 prefix matching ("en" ~ "en-US"):
  chosen = en-US

acceptMediaParams: media-type parameters take part:
  chosen = text/csv;header=present
  1000/1000  text/csv;header=present
  700/1000  text/csv
  500/1000  image/webp
  300/1000  text/markdown

rankEncoding: every acceptable coding, best first:
  1000/1000  gzip
  900/1000  br
  1/1000  identity

parseStrict and toString:
  EN-gb ; q=0.800 , fr;q=1.0, *;q=0.10  ->  en-gb;q=0.8, fr, *;q=0.1
  en;q=0.8x  ->  (malformed)
  en;q=1.5  ->  (malformed)

LangRange: filtering and lookup (RFC 4647):
  filterExtended [sl-*-IT] = sl-Latn-IT
  truncations sl-Latn-IT-x-note = sl-latn-it-x-note, sl-latn-it, sl-latn, sl
  acceptLanguage       sl-Cyrl-RS -> (none)
  acceptLanguageLookup sl-Cyrl-RS -> sl

NegotiateHttp: from an sml-http header collection:
  media    = application/json
  encoding = identity  (empty Accept-Encoding: identity only)
  language = hr  (no Accept-Language: first offer)
```

## Build

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
```

**309 deterministic checks**, green under both compilers with byte-identical
output. The headers and tags in the suite were written for it; they exercise the
rules of RFC 9110 §12.4.2 and §12.5 and RFC 4647 §3.3 and §3.4. Among them: all
1884 headers of up to three elements over four ranges and three weights, for
each of Accept, Accept-Encoding and Accept-Language, checked against a separate
model of the selection rule; 20000 generated range/tag pairs and 20000 lookups
checked against second implementations; every byte value and 4000 generated
strings through every added function with no exception; and inputs of 100000
elements.

## Installation

```
require {
  github.com/sjqtentacles/sml-negotiate
}
```

then `smlpkg sync`, or vendor under `lib/github.com/sjqtentacles/sml-negotiate/`
and reference `sml-negotiate.mlb`.

## Layout

```
lib/github.com/sjqtentacles/
  sml-negotiate/
    negotiate.{sig,sml}  Accept / Accept-Encoding / Accept-Language q-value negotiation
                         (structures Negotiate and LangRange; Basis only)
    negotiate-http.{sig,sml}  NegotiateHttp: the same from sml-http Headers
    sources.mlb sml-negotiate.mlb
  sml-http/ sml-uri/     vendored dependencies (committed)
test/                    Harness suite (309 checks): test.sml, test-features.sml
```

## License

MIT. See [LICENSE](LICENSE).
