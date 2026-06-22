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
    in
      Harness.run ()
    end

  val run = runAll
end
