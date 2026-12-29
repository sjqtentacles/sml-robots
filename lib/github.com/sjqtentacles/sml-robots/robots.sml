(* robots.sml - pure RFC 9309 robots.txt parser and matcher. No IO. See
   robots.sig for the grouping and matching rules. *)

structure Robots :> ROBOTS =
struct

  datatype rule = Allow of string | Disallow of string

  type group = { agents : string list
               , rules  : rule list
               , crawlDelay : real option }

  type robots = { groups : group list, sitemaps : string list }

  (* ---- string helpers ---- *)

  fun lower s = String.map Char.toLower s

  fun indexWhere (s, p) =
    let
      val n = String.size s
      fun go i = if i >= n then NONE else if p (String.sub (s, i)) then SOME i else go (i + 1)
    in go 0 end

  fun isWs c = c = #" " orelse c = #"\t" orelse c = #"\r" orelse c = #"\n"

  fun trim s =
    let
      val n = String.size s
      fun fwd i = if i < n andalso isWs (String.sub (s, i)) then fwd (i + 1) else i
      fun bwd i = if i > 0 andalso isWs (String.sub (s, i - 1)) then bwd (i - 1) else i
      val a = fwd 0
      val b = bwd n
    in if a >= b then "" else String.substring (s, a, b - a) end

  fun splitLines s =
    let
      val n = String.size s
      fun emit (start, i, acc) = String.substring (s, start, i - start) :: acc
      fun loop (i, start, acc) =
        if i >= n then
          (if i > start then List.rev (emit (start, i, acc)) else List.rev acc)
        else
          (case String.sub (s, i) of
             #"\n" => loop (i + 1, i + 1, emit (start, i, acc))
           | #"\r" =>
               let val j = if i + 1 < n andalso String.sub (s, i + 1) = #"\n"
                           then i + 2 else i + 1
               in loop (j, j, emit (start, i, acc)) end
           | _ => loop (i + 1, start, acc))
    in loop (0, 0, []) end

  (* ---- parsing ---- *)

  fun stripComment line =
    case indexWhere (line, fn c => c = #"#") of
      NONE => line
    | SOME k => String.substring (line, 0, k)

  fun parseLine line =
    case indexWhere (line, fn c => c = #":") of
      NONE => NONE
    | SOME k =>
        let
          val field = lower (trim (String.substring (line, 0, k)))
          val value = trim (String.extract (line, k + 1, NONE))
        in if field = "" then NONE else SOME (field, value) end

  (* digits, optionally with a fraction; the whole value must be consumed, so
     signs, exponents and trailing text such as "10s" are rejected. *)
  fun parseDelay s =
    let
      val (whole, rest) = Substring.splitl Char.isDigit (Substring.full s)
      val frac = Substring.string rest
      val fracOk =
        frac = "" orelse
        (String.sub (frac, 0) = #"." andalso String.size frac > 1
         andalso indexWhere (String.extract (frac, 1, NONE), not o Char.isDigit) = NONE)
    in
      if fracOk andalso (Substring.size whole > 0 orelse frac <> "") then
        (case Real.fromString s of
           SOME d => if Real.isFinite d then SOME d else NONE
         | NONE => NONE) handle Overflow => NONE
      else NONE
    end

  (* a leading UTF-8 byte-order mark is not part of the first line. *)
  fun dropBom s =
    if String.isPrefix "\239\187\191" s then String.extract (s, 3, NONE) else s

  fun parse text =
    let
      val s = dropBom text
      val fields =
        List.mapPartial (fn l => parseLine (trim (stripComment l))) (splitLines s)

      fun flush (gs, ags, rs, dl, has) =
        if has then { agents = List.rev ags, rules = List.rev rs, crawlDelay = dl } :: gs
        else gs

      fun step ((field, value), (gs, ags, rs, dl, has, lr, sm)) =
        case field of
          "user-agent" =>
            if lr andalso has then
              (flush (gs, ags, rs, dl, has), [value], [], NONE, true, false, sm)
            else
              (gs, value :: ags, rs, dl, true, false, sm)
        | "disallow" =>
            if has then (gs, ags, Disallow value :: rs, dl, has, true, sm)
            else (gs, ags, rs, dl, has, lr, sm)
        | "allow" =>
            if has then (gs, ags, Allow value :: rs, dl, has, true, sm)
            else (gs, ags, rs, dl, has, lr, sm)
        | "crawl-delay" =>
            if has then
              let val dl' = case parseDelay value of SOME d => SOME d | NONE => dl
              in (gs, ags, rs, dl', has, true, sm) end
            else (gs, ags, rs, dl, has, lr, sm)
        | "sitemap" => (gs, ags, rs, dl, has, lr, value :: sm)
        | _ => (gs, ags, rs, dl, has, lr, sm)

      val (gs, ags, rs, dl, has, _, sm) =
        List.foldl step ([], [], [], NONE, false, false, []) fields
      val finalGs = flush (gs, ags, rs, dl, has)
    in
      { groups = List.rev finalGs, sitemaps = List.rev sm }
    end

  fun groups ({groups = g, ...} : robots) = g
  fun sitemaps ({sitemaps = s, ...} : robots) = s

  (* ---- agent selection ---- *)

  (* longest non-* prefix match wins; the * groups are the fallback. Every
     group that ties for the best match is returned, in file order: RFC 9309
     section 2.2.1 combines the rules of all groups matching the agent. Empty
     tokens name no agent and are ignored. *)
  fun selectGroups (gs : group list) ua =
    let
      val ual = lower ua
      fun best (g : group) =
        List.foldl
          (fn (a, b) =>
             if a <> "" andalso a <> "*" andalso String.isPrefix (lower a) ual
             then Int.max (b, String.size a) else b)
          0 (#agents g)
      val scored = List.map (fn g => (best g, g)) gs
      val top = List.foldl (fn ((b, _), m) => Int.max (b, m)) 0 scored
    in
      if top > 0 then List.mapPartial (fn (b, g) => if b = top then SOME g else NONE) scored
      else List.filter (fn g => List.exists (fn a => a = "*") (#agents g)) gs
    end

  (* ---- path pattern matching ---- *)

  val hexDigits = "0123456789ABCDEF"

  fun percentEncode c =
    let val k = Char.ord c
    in String.implode [#"%", String.sub (hexDigits, k div 16),
                       String.sub (hexDigits, k mod 16)] end

  fun hexVal c =
    if Char.isDigit c then Char.ord c - Char.ord #"0"
    else Char.ord (Char.toUpper c) - Char.ord #"A" + 10

  fun isUnreserved c =
    Char.isAlphaNum c orelse c = #"-" orelse c = #"." orelse c = #"_" orelse c = #"~"

  (* RFC 9309 section 2.2.2: put a path in the form in which octets are
     compared. Percent-encoded unreserved characters are decoded, other escapes
     are kept with upper-case hex digits, and octets above 0x7F are encoded, as
     are the characters satisfying `special`. *)
  fun normalize special s =
    let
      val n = String.size s
      fun hexAt i = i < n andalso Char.isHexDigit (String.sub (s, i))
      fun go (i, acc) =
        if i >= n then String.concat (List.rev acc)
        else
          let val c = String.sub (s, i) in
            if c = #"%" andalso hexAt (i + 1) andalso hexAt (i + 2) then
              let val d = Char.chr (16 * hexVal (String.sub (s, i + 1))
                                    + hexVal (String.sub (s, i + 2)))
              in go (i + 3, (if isUnreserved d then String.str d else percentEncode d) :: acc) end
            else if Char.ord c > 127 orelse special c then go (i + 1, percentEncode c :: acc)
            else go (i + 1, String.str c :: acc)
          end
    in go (0, []) end

  (* In a rule `*` is a wildcard, and so is a trailing `$`, which `compilePat`
     removes first. Section 2.2.3 has rules spell the literal characters %2A
     and %24, so they are encoded in request paths to meet them. *)
  val normalizePat = normalize (fn c => c = #"$")
  val normalizePath = normalize (fn c => c = #"*" orelse c = #"$")

  fun compilePat pat =
    if String.isSuffix "$" pat
    then (normalizePat (String.substring (pat, 0, String.size pat - 1)), true)
    else (normalizePat pat, false)

  (* glob match: '*' matches any run; when `anchored`, the whole path must be
     consumed, otherwise a prefix suffices. Only the last '*' is ever retried,
     so the cost is bounded by pattern length times path length. *)
  fun globMatch (pat, path, anchored) =
    let
      val pn = String.size pat and sn = String.size path
      (* star = SOME (pattern index after the last '*', path index it is tried at) *)
      fun go (i, j, star) =
        if i >= pn then not anchored orelse j >= sn orelse retry star
        else
          case String.sub (pat, i) of
            #"*" => go (i + 1, j, SOME (i + 1, j))
          | c =>
              if j >= sn then false
              else if String.sub (path, j) = c then go (i + 1, j + 1, star)
              else retry star
      and retry NONE = false
        | retry (SOME (i, j)) = j < sn andalso go (i, j + 1, SOME (i, j + 1))
    in go (0, 0, NONE) end

  (* a request with no path component asks for the root. *)
  fun requestPath path =
    normalizePath (if path = "" orelse String.isPrefix "?" path then "/" ^ path else path)

  fun decide (rules, path) =
    let
      fun consider (rule, best) =
        let
          val (isAllow, raw) =
            case rule of Allow p => (true, p) | Disallow p => (false, p)
          val (pat, anchored) = compilePat raw
        in
          (* an empty pattern imposes no restriction (matches nothing). *)
          if raw = "" orelse not (globMatch (pat, path, anchored)) then best
          else
            (* a `$` counts as one octet, although compilePat encodes it *)
            let val len = String.size (normalize (fn _ => false) raw) in
              case best of
                NONE => SOME (len, isAllow)
              | SOME (bl, _) =>
                  if len > bl then SOME (len, isAllow)
                  else if len = bl andalso isAllow then SOME (len, true)
                  else best
            end
        end
      val best = List.foldl consider NONE rules
    in
      case best of NONE => true | SOME (_, isAllow) => isAllow
    end

  (* /robots.txt itself is always allowed (section 2.2.2). *)
  fun isAllowed (r : robots) {userAgent, path} =
    let val p = requestPath path in
      p = "/robots.txt"
      orelse decide (List.concat (List.map #rules (selectGroups (#groups r) userAgent)), p)
    end

  fun crawlDelay (r : robots) ua =
    case List.mapPartial #crawlDelay (selectGroups (#groups r) ua) of
      [] => NONE
    | d :: _ => SOME d
end
