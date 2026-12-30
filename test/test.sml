(* Tests for sml-robots: RFC 9309 robots.txt parsing and matching. Reference
   vectors are real robots.txt fragments and the access decisions specified by
   RFC 9309. *)

structure Tests =
struct
  open Harness
  structure R = Robots

  fun allowed r ua path = R.isAllowed r {userAgent = ua, path = path}

  fun realEq (NONE, NONE) = true
    | realEq (SOME a, SOME b) = Real.abs (a - b) < 1e~9
    | realEq _ = false

  fun runAll () =
    let
      (* =============== basic allow/disallow with longest match =============== *)
      val () = section "longest-match: Disallow vs more specific Allow"
      val r1 = R.parse "User-agent: *\nDisallow: /private/\nAllow: /private/public\n"
      val () = checkBool "secret under /private/ is blocked"
                 (false, allowed r1 "anybot" "/private/secret")
      val () = checkBool "/private/public is allowed (longer Allow wins)"
                 (true, allowed r1 "anybot" "/private/public")
      val () = checkBool "/private/public/page allowed"
                 (true, allowed r1 "anybot" "/private/public/page")
      val () = checkBool "unrelated path allowed by default"
                 (true, allowed r1 "anybot" "/index.html")
      val () = checkInt "one group parsed" (1, List.length (R.groups r1))

      (* =============== Allow wins ties =============== *)
      val () = section "equal-length Allow beats Disallow"
      val r2 = R.parse "User-agent: *\nAllow: /p\nDisallow: /p\n"
      val () = checkBool "tie goes to Allow" (true, allowed r2 "bot" "/p")

      (* =============== agent selection: specific overrides * =============== *)
      val () = section "specific user-agent overrides the * group"
      val r3 = R.parse (String.concat
        [ "User-agent: *\n"
        , "Disallow: /\n"
        , "\n"
        , "User-agent: Googlebot\n"
        , "Allow: /\n"
        , "Disallow: /nogoogle/\n" ])
      val () = checkInt "two groups parsed" (2, List.length (R.groups r3))
      val () = checkBool "Googlebot allowed on open path"
                 (true, allowed r3 "Googlebot" "/anything")
      val () = checkBool "Googlebot blocked under /nogoogle/"
                 (false, allowed r3 "Googlebot" "/nogoogle/x")
      val () = checkBool "agent match is case-insensitive"
                 (true, allowed r3 "googlebot" "/anything")
      val () = checkBool "prefix product token matches group"
                 (true, allowed r3 "Googlebot-News/1.0" "/anything")
      val () = checkBool "other bot falls to * and is blocked"
                 (false, allowed r3 "SomeOtherBot" "/anything")

      (* =============== wildcards and end-anchor =============== *)
      val () = section "wildcard * and end-anchor $"
      val r4 = R.parse "User-agent: *\nDisallow: /*.gif$\n"
      val () = checkBool ".gif blocked"
                 (false, allowed r4 "bot" "/images/cat.gif")
      val () = checkBool ".gif.html allowed (anchor requires end)"
                 (true, allowed r4 "bot" "/images/cat.gif.html")
      val () = checkBool ".png allowed"
                 (true, allowed r4 "bot" "/cat.png")
      val r4b = R.parse "User-agent: *\nDisallow: /*?\nAllow: /*?page=\n"
      val () = checkBool "query blocked by /*?"
                 (false, allowed r4b "bot" "/search?q=1")
      val () = checkBool "longer allow re-permits page= query"
                 (true, allowed r4b "bot" "/search?page=2")

      (* =============== root anchor =============== *)
      val () = section "root $ anchor"
      val r5 = R.parse "User-agent: *\nDisallow: /\nAllow: /$\n"
      val () = checkBool "root path allowed by /$"
                 (true, allowed r5 "bot" "/")
      val () = checkBool "any deeper path disallowed by /"
                 (false, allowed r5 "bot" "/page")

      (* =============== empty Disallow = allow all =============== *)
      val () = section "empty Disallow imposes no restriction"
      val r6 = R.parse "User-agent: *\nDisallow:\n"
      val () = checkBool "empty disallow allows /anything"
                 (true, allowed r6 "bot" "/anything")
      val () = checkBool "empty disallow allows /"
                 (true, allowed r6 "bot" "/")

      (* =============== crawl-delay =============== *)
      val () = section "Crawl-delay"
      val r7 = R.parse "User-agent: *\nCrawl-delay: 10\nDisallow: /tmp/\n"
      val () = checkBool "crawl-delay 10 parsed"
                 (true, realEq (SOME 10.0, R.crawlDelay r7 "anybot"))
      val r7b = R.parse (String.concat
        [ "User-agent: *\nCrawl-delay: 1\n\n"
        , "User-agent: slowbot\nCrawl-delay: 2.5\n" ])
      val () = checkBool "fractional crawl-delay for slowbot"
                 (true, realEq (SOME 2.5, R.crawlDelay r7b "slowbot"))
      val () = checkBool "default crawl-delay from * group"
                 (true, realEq (SOME 1.0, R.crawlDelay r7b "otherbot"))
      val () = checkBool "no group, no crawl-delay"
                 (true, realEq (NONE, R.crawlDelay (R.parse "") "bot"))

      (* =============== sitemaps =============== *)
      val () = section "Sitemap collection"
      val r8 = R.parse (String.concat
        [ "Sitemap: https://example.com/sitemap.xml\n"
        , "User-agent: *\n"
        , "Disallow: /private/\n"
        , "Sitemap: https://example.com/news.xml\n" ])
      val () = checkStringList "sitemaps collected in order"
                 (["https://example.com/sitemap.xml", "https://example.com/news.xml"],
                  R.sitemaps r8)
      val () = checkBool "private still blocked alongside sitemaps"
                 (false, allowed r8 "bot" "/private/x")

      (* =============== comments and whitespace =============== *)
      val () = section "comments and whitespace tolerated"
      val r9 = R.parse (String.concat
        [ "# a comment line\n"
        , "User-agent: *    # trailing comment\n"
        , "  Disallow:  /admin/   \n" ])
      val () = checkBool "comment-stripped disallow works"
                 (false, allowed r9 "bot" "/admin/panel")
      val () = checkStringList "agents parsed despite comment"
                 (["*"], #agents (hd (R.groups r9)))

      (* =============== no rules at all =============== *)
      val () = section "empty / ruleless files allow everything"
      val () = checkBool "empty file allows all"
                 (true, allowed (R.parse "") "bot" "/x")
      val () = checkBool "file without matching group allows all"
                 (true, allowed (R.parse "User-agent: specificbot\nDisallow: /\n")
                                "differentbot" "/x")

      (* =============== several groups for one agent =============== *)
      val () = section "groups matching the same agent are combined"
      val r10 = R.parse (String.concat
        [ "User-agent: a\nDisallow: /x\n\n"
        , "User-agent: *\nDisallow: /star1\nCrawl-delay: 7\n\n"
        , "User-agent: A\nDisallow: /y\nCrawl-delay: 3\n\n"
        , "User-agent: *\nDisallow: /star2\n\n"
        , "User-agent: abc\nDisallow: /z\n" ])
      val () = checkBool "first group's rule applies" (false, allowed r10 "a" "/x")
      val () = checkBool "second group's rule applies" (false, allowed r10 "a" "/y")
      val () = checkBool "* rules do not leak in" (true, allowed r10 "a" "/star1")
      val () = checkBool "shorter token's rules do not leak in" (true, allowed r10 "abc" "/x")
      val () = checkBool "first * group applies" (false, allowed r10 "other" "/star1")
      val () = checkBool "second * group applies" (false, allowed r10 "other" "/star2")
      val () = checkBool "crawl-delay is the first among the groups"
                 (true, realEq (SOME 3.0, R.crawlDelay r10 "a"))

      (* =============== byte-order mark =============== *)
      val () = section "UTF-8 byte-order mark"
      val r11 = R.parse "\239\187\191User-agent: *\nDisallow: /\n"
      val () = checkInt "group after BOM parsed" (1, List.length (R.groups r11))
      val () = checkBool "rules after BOM apply" (false, allowed r11 "bot" "/x")
      val () = checkInt "BOM alone" (0, List.length (R.groups (R.parse "\239\187\191")))

      (* =============== empty User-agent =============== *)
      val () = section "empty User-agent value names no agent"
      val r12 = R.parse "User-agent:\nDisallow: /\n\nUser-agent: *\nAllow: /\n"
      val () = checkBool "* group used" (true, allowed r12 "anybot" "/x")
      val () = checkBool "no fallback group: allowed"
                 (true, allowed (R.parse "User-agent:\nDisallow: /\n") "anybot" "/x")

      (* =============== wildcard cost =============== *)
      val () = section "wildcards do not blow up"
      fun rep (n, s) = String.concat (List.tabulate (n, fn _ => s))
      val r13 = R.parse ("User-agent: *\nDisallow: /" ^ rep (30, "*a") ^ "*b\n")
      val () = checkBool "30 stars, 5000-byte path, no match"
                 (true, allowed r13 "bot" ("/" ^ rep (5000, "a")))
      val () = checkBool "30 stars, 5000-byte path, match"
                 (false, allowed r13 "bot" ("/" ^ rep (5000, "a") ^ "b"))
      fun hit pat path = not (allowed (R.parse ("User-agent: *\nDisallow: " ^ pat ^ "\n")) "bot" path)
      val () = checkBool "anchored star retries to the end" (true, hit "/*ab$" "/abxabab")
      val () = checkBool "anchored star, no match" (false, hit "/*ab$" "/ababx")
      val () = checkBool "trailing star before anchor" (true, hit "/a**$" "/abc")
      val () = checkBool "star matches empty run" (true, hit "/a*b*c" "/abc")
      val () = checkBool "star order matters" (false, hit "/a*c*b$" "/abc")

      (* =============== percent-encoding (RFC 9309 section 2.2.2) =============== *)
      val () = section "percent-encoding normalisation"
      val () = checkBool "RFC: /foo/bar/%62%61%7A matches /foo/bar/baz"
                 (true, hit "/foo/bar/%62%61%7A" "/foo/bar/baz")
      val () = checkBool "RFC: raw UTF-8 rule matches encoded path"
                 (true, hit "/foo/bar/\227\131\132" "/foo/bar/%E3%83%84")
      val () = checkBool "encoded rule matches raw UTF-8 path"
                 (true, hit "/foo/bar/%e3%83%84" "/foo/bar/\227\131\132")
      val () = checkBool "rule ~ matches path %7E" (true, hit "/~joe/" "/%7Ejoe/x")
      val () = checkBool "hex digits compare case-insensitively" (true, hit "/a%3cd" "/a%3Cd")
      val () = checkBool "reserved %2F is not /" (false, hit "/a%2Fb" "/a/b")
      val () = checkBool "path case still matters" (false, hit "/a%41" "/aa")
      val () = checkBool "malformed escapes stay literal" (true, hit "/a%zz%4" "/a%zz%4")
      val () = checkBool "%2A in a rule matches a literal *" (true, hit "/x%2Ay" "/x*y")
      val () = checkBool "%2A in a rule is not a wildcard" (false, hit "/x%2Ay" "/xzy")
      val () = checkBool "%24 in a rule matches a trailing $" (true, hit "/foo-%24" "/foo-$")
      val () = checkBool "$ inside a rule is literal" (true, hit "/a$b" "/a$bc")
      val () = checkBool "precedence uses the normalised length"
                 (true, allowed (R.parse "User-agent: *\nDisallow: /%62%61\nAllow: /ba\n") "bot" "/ba")
      val () = checkBool "a literal $ counts once towards the length"
                 (true, allowed (R.parse "User-agent: *\nDisallow: /a$bc\nAllow: /a*bcd\n") "bot" "/a$bcd")
      val () = checkBool "and so does a trailing $"
                 (false, allowed (R.parse "User-agent: *\nAllow: /a*c\nDisallow: /abc$\n") "bot" "/abc")
      val () = checkBool "groups keep the rule text as written"
                 (true, #rules (hd (R.groups (R.parse "User-agent: *\nAllow: /%7ejoe\n")))
                        = [R.Allow "/%7ejoe"])

      (* =============== empty path and /robots.txt =============== *)
      val () = section "empty path and /robots.txt"
      val r14 = R.parse "User-agent: *\nDisallow: /\n"
      val () = checkBool "empty path is the root" (false, allowed r14 "bot" "")
      val () = checkBool "query without a path is under the root" (false, allowed r14 "bot" "?q=1")
      val () = checkBool "empty path meets /$" (true, allowed r5 "bot" "")
      val () = checkBool "/robots.txt always allowed" (true, allowed r14 "bot" "/robots.txt")
      val () = checkBool "only exactly /robots.txt" (false, allowed r14 "bot" "/robots.txt.bak")

      (* =============== malformed crawl-delay =============== *)
      val () = section "malformed Crawl-delay is ignored"
      fun delay s = R.crawlDelay (R.parse ("User-agent: *\nCrawl-delay: " ^ s ^ "\n")) "bot"
      val () = List.app
                 (fn s => checkBool ("ignored: " ^ s) (true, realEq (NONE, delay s)))
                 ["-5", "~5", "+5", "10s", "1.5.2", "5.", ".", "1e3", "inf", "nan"]
      val () = checkBool "0 accepted" (true, realEq (SOME 0.0, delay "0"))
      val () = checkBool "0.25 accepted" (true, realEq (SOME 0.25, delay "0.25"))
      val () = checkBool ".5 accepted" (true, realEq (SOME 0.5, delay ".5"))
      val () = checkBool "bad line keeps the earlier value"
                 (true, realEq (SOME 2.0, delay "2\nCrawl-delay: 9x"))
      val () = checkBool "number too large for a real"
                 (true, realEq (NONE, delay (rep (400, "9"))))
    in
      Harness.run ()
    end

  val run = runAll
end
