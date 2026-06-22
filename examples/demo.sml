(* demo.sml - parse a small robots.txt and answer access / crawl-delay /
   sitemap queries. Deterministic: identical output on every run and on both
   compilers. *)

structure R = Robots

(* forced-decimal real formatter: always a decimal point, leading '-' not '~'. *)
fun fmtReal n r =
  let val s = Real.fmt (StringCvt.FIX (SOME n)) r
  in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

val txt =
  String.concat
    [ "Sitemap: https://example.com/sitemap.xml\n"
    , "\n"
    , "User-agent: *\n"
    , "Crawl-delay: 10\n"
    , "Disallow: /private/\n"
    , "Allow: /private/public\n"
    , "Disallow: /*.gif$\n"
    , "\n"
    , "User-agent: Googlebot\n"
    , "Allow: /\n"
    , "Disallow: /nogoogle/\n" ]

val robots = R.parse txt

val () = print ("Parsed " ^ Int.toString (List.length (R.groups robots)) ^ " groups, "
                ^ Int.toString (List.length (R.sitemaps robots)) ^ " sitemap(s).\n")
val () = print "\nSitemaps:\n"
val () = List.app (fn u => print ("  " ^ u ^ "\n")) (R.sitemaps robots)

fun ask ua path =
  print ("  " ^ ua ^ " " ^ path ^ " -> "
         ^ (if R.isAllowed robots {userAgent = ua, path = path} then "allowed" else "blocked")
         ^ "\n")

val () = print "\nAccess decisions:\n"
val () = ask "anybot" "/private/secret"
val () = ask "anybot" "/private/public/page"
val () = ask "anybot" "/photos/cat.gif"
val () = ask "anybot" "/index.html"
val () = ask "Googlebot" "/nogoogle/x"
val () = ask "Googlebot" "/photos/cat.gif"

fun showDelay ua =
  print ("  " ^ ua ^ " -> "
         ^ (case R.crawlDelay robots ua of
              SOME d => fmtReal 1 d ^ "s"
            | NONE => "none") ^ "\n")

val () = print "\nCrawl-delay:\n"
val () = showDelay "anybot"
val () = showDelay "Googlebot"
