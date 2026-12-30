(* robots.sig

   A pure parser and matcher for `robots.txt`, the Robots Exclusion Protocol
   standardised as RFC 9309. No IO, no networking: `parse` turns the text of a
   robots.txt file into a value, and the queries below answer access and
   crawl-delay questions deterministically. The same inputs always produce the
   same outputs under MLton and Poly/ML.

   Scope note: this library is intentionally dependency-free and covers
   robots.txt only. It does NOT parse `sitemap.xml` (that would require an XML
   dependency); `Sitemap:` directives are collected as plain URL strings.

   Parsing follows RFC 9309 grouping: one or more consecutive `User-agent`
   lines begin a group; the `Allow`/`Disallow`/`Crawl-delay` lines that follow
   belong to it, until the next `User-agent` line (after a rule) starts a new
   group. `Sitemap` lines are file-global.

   Matching follows RFC 9309 section 2.2:
     - user-agent selection is case-insensitive; a group token matches when it
       is a prefix of the crawler's product token; the longest matching token
       wins; `*` is the fallback group; when several groups tie for the
       longest token, their rules are combined;
     - among the selected rules, the rule with the longest matching path
       pattern wins; ties go to `Allow`;
     - path patterns support `*` (any run of characters) and a trailing `$`
       (end-of-path anchor); an empty `Disallow` imposes no restriction;
     - rule and request paths are compared after normalising percent-encoding:
       escaped unreserved characters are decoded, hex digits are upper-cased
       and octets above 0x7F are encoded; reserved characters stay as written,
       so `/` and `%2F` differ; `%2A` and `%24` in a rule match a literal `*`
       and `$`;
     - paths are matched case-sensitively; an empty path means `/`;
       `/robots.txt` is always allowed; with no matching rule, access is
       allowed. *)

signature ROBOTS =
sig
  datatype rule = Allow of string | Disallow of string

  type group = { agents : string list
               , rules  : rule list
               , crawlDelay : real option }

  type robots

  (* Parse the text of a robots.txt file. Never raises. *)
  val parse : string -> robots

  (* The parsed groups, in file order. *)
  val groups : robots -> group list

  (* File-global `Sitemap:` URLs, in file order. *)
  val sitemaps : robots -> string list

  (* RFC 9309 access decision for a user agent and request path. *)
  val isAllowed : robots -> { userAgent : string, path : string } -> bool

  (* `Crawl-delay` for the group matching the user agent, if any: the first one
     when several groups match. Only `digits`, `digits.digits` and `.digits`
     are accepted; any other value is ignored. *)
  val crawlDelay : robots -> string -> real option
end
