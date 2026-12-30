(* Tests for sml-negotiate, against RFC 9110 examples. *)

structure NegotiateTests =
struct
  open Harness

  fun run () =
    let
      val () = section "parse weighted list"
      val es = Negotiate.parse "text/html;q=0.8, application/json"
      val () = checkInt "two entries" (2, List.length es)
      val () = checkString "first value" ("text/html", #value (List.nth (es, 0)))
      val () = checkBool "first q" (true, Real.== (#q (List.nth (es, 0)), 0.8))
      val () = checkBool "second q default 1" (true, Real.== (#q (List.nth (es, 1)), 1.0))

      val () = section "Accept media negotiation (RFC 9110 q-rules)"
      (* json has implicit q=1, html has q=0.8 -> json wins *)
      val () = checkBool "prefers higher q"
                 (true, Negotiate.acceptMedia
                          { header = "text/html;q=0.8, application/json"
                          , offers = ["text/html", "application/json"] }
                        = SOME "application/json")
      val () = checkBool "type/* wildcard"
                 (true, Negotiate.acceptMedia
                          { header = "text/*"
                          , offers = ["application/json", "text/plain"] }
                        = SOME "text/plain")
      val () = checkBool "*/* matches first offer"
                 (true, Negotiate.acceptMedia
                          { header = "*/*"
                          , offers = ["application/json", "text/html"] }
                        = SOME "application/json")
      val () = checkBool "no acceptable offer"
                 (true, Negotiate.acceptMedia
                          { header = "image/png"
                          , offers = ["text/html"] } = NONE)
      val () = checkBool "q=0 excludes"
                 (true, Negotiate.acceptMedia
                          { header = "text/html;q=0, application/json;q=0.5"
                          , offers = ["text/html", "application/json"] }
                        = SOME "application/json")
      val () = checkBool "empty header -> first offer"
                 (true, Negotiate.acceptMedia
                          { header = "", offers = ["text/html", "x"] }
                        = SOME "text/html")

      val () = section "Accept-Encoding"
      val () = checkBool "prefers gzip"
                 (true, Negotiate.acceptEncoding
                          { header = "gzip, deflate;q=0.5"
                          , offers = ["deflate", "gzip"] } = SOME "gzip")
      val () = checkBool "* wildcard"
                 (true, Negotiate.acceptEncoding
                          { header = "*"
                          , offers = ["br"] } = SOME "br")
      val () = checkBool "identity fallback"
                 (true, Negotiate.acceptEncoding
                          { header = "br"   (* not offered *)
                          , offers = ["gzip", "identity"] } = SOME "identity")
      val () = checkBool "identity disabled -> NONE"
                 (true, Negotiate.acceptEncoding
                          { header = "identity;q=0"
                          , offers = ["identity"] } = NONE)

      val () = section "Accept-Language (prefix matching)"
      val () = checkBool "en matches en-US"
                 (true, Negotiate.acceptLanguage
                          { header = "en"
                          , offers = ["fr", "en-US"] } = SOME "en-US")
      val () = checkBool "exact preferred by q"
                 (true, Negotiate.acceptLanguage
                          { header = "fr;q=0.9, en;q=0.8"
                          , offers = ["en-US", "fr-CA"] } = SOME "fr-CA")
      val () = checkBool "no match"
                 (true, Negotiate.acceptLanguage
                          { header = "de"
                          , offers = ["en", "fr"] } = NONE)

      val () = section "whitespace tolerance"
      val es2 = Negotiate.parse "  text/html ;  q=0.7  ,  text/plain  "
      val () = checkBool "trims tokens" (true, #value (List.nth (es2, 0)) = "text/html")
      val () = checkBool "trims q" (true, Real.== (#q (List.nth (es2, 0)), 0.7))

      fun optStr NONE = "NONE" | optStr (SOME s) = "SOME " ^ s
      fun media name (header, offers, expected) =
        checkString name (expected, optStr (Negotiate.acceptMedia
                                              { header = header, offers = offers }))
      fun enc name (header, offers, expected) =
        checkString name (expected, optStr (Negotiate.acceptEncoding
                                              { header = header, offers = offers }))
      fun encOpt name (header, offers, expected) =
        checkString name (expected, optStr (Negotiate.acceptEncodingOpt
                                              { header = header, offers = offers }))
      fun lang name (header, offers, expected) =
        checkString name (expected, optStr (Negotiate.acceptLanguage
                                              { header = header, offers = offers }))

      val () = section "most specific entry decides (RFC 9110 12.5.1, 12.5.3)"
      val () = media "exact q=0 beats */*" ("text/html;q=0, */*", ["text/html"], "NONE")
      val () = media "*/* still covers the rest"
                 ("text/html;q=0, */*", ["text/html", "text/plain"], "SOME text/plain")
      val () = media "type/* q=0 beats */*"
                 ("*/*, text/*;q=0", ["text/html", "image/png"], "SOME image/png")
      val () = media "exact beats type/* q=0"
                 ("text/*;q=0, text/html;q=0.5", ["text/plain", "text/html"], "SOME text/html")
      val () = media "low exact q loses to a wildcard offer"
                 ("text/html;q=0.2, */*;q=0.5", ["text/html", "image/png"], "SOME image/png")
      val () = media "equal rank takes the highest q"
                 ("text/html;q=0.2, text/html;q=0.9, text/plain;q=0.5"
                 , ["text/plain", "text/html"], "SOME text/html")
      val () = enc "coding q=0 beats *" ("gzip;q=0, *", ["gzip"], "NONE")
      val () = enc "* covers unlisted codings" ("gzip;q=0, *", ["gzip", "br"], "SOME br")
      val () = enc "identity q=0 beats an earlier *"
                 ("*;q=0.5, identity;q=0", ["identity"], "NONE")
      val () = enc "*;q=0 disables identity" ("gzip, *;q=0", ["identity"], "NONE")
      val () = enc "listed identity survives *;q=0"
                 ("*;q=0, identity;q=0.5", ["gzip", "identity"], "SOME identity")
      val () = lang "range q=0 beats *" ("en;q=0, *", ["en-US"], "NONE")
      val () = lang "longest range decides"
                 ("en, en-US;q=0", ["en-US", "en-GB"], "SOME en-GB")

      val () = section "empty and absent headers (RFC 9110 12.5.3)"
      val () = enc "acceptEncoding takes a blank header as absent"
                 (" ", ["gzip", "identity"], "SOME gzip")
      val () = enc "list of empty elements -> identity"
                 (",", ["gzip", "identity"], "SOME identity")
      val () = encOpt "present but blank, no identity offered" (SOME " ", ["gzip"], "NONE")
      val () = encOpt "absent Accept-Encoding -> first offer"
                 (NONE, ["gzip", "identity"], "SOME gzip")
      val () = encOpt "absent Accept-Encoding, no offers" (NONE, [], "NONE")
      val () = encOpt "present but empty -> identity"
                 (SOME "", ["gzip", "identity"], "SOME identity")
      val () = media "list of empty elements -> first offer"
                 (",", ["text/html"], "SOME text/html")
      val () = lang "empty Accept-Language list -> first offer"
                 (" , ", ["en", "fr"], "SOME en")

      val () = section "quoted parameter values (RFC 9110 5.6.4)"
      fun entries h =
        List.map (fn { value, q } => value ^ "@" ^ Real.fmt (StringCvt.FIX (SOME 2)) q)
          (Negotiate.parse h)
      val () = checkStringList "quoted comma"
                 (["text/plain@0.50", "x/y@1.00"]
                 , entries "text/plain;format=\"a,b\";q=0.5, x/y")
      val () = checkStringList "quoted semicolon hides no q"
                 (["text/plain@0.50"], entries "text/plain;format=\"a;q=0.1\";q=0.5")
      val () = checkStringList "escaped quote and backslash"
                 (["a/b@0.50", "c/d@0.25"]
                 , entries "a/b;x=\"\\\",\\\\\";q=0.5, c/d;q=0.25")
      val () = checkStringList "unterminated quote runs to the end"
                 (["a/b@1.00"], entries "a/b;x=\"c, d/e;q=0.5\\")

      val () = section "identity fallback returns the caller's offer"
      val () = enc "offer spelling kept" ("br", ["Identity"], "SOME Identity")
    in
      ()
    end
end
