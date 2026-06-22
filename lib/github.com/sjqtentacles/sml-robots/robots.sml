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

  fun parse s =
    let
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
              let val dl' = case Real.fromString value of SOME r => SOME r | NONE => dl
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

  (* longest non-* prefix match wins; * group is the fallback. *)
  fun selectGroup (gs : group list) ua =
    let
      val ual = lower ua
      fun tokenScan ([], b, star) = (b, star)
        | tokenScan (a :: rest, b, star) =
            let val al = lower a in
              if al = "*" then tokenScan (rest, b, true)
              else if String.isPrefix al ual then
                tokenScan (rest, Int.max (b, String.size al), star)
              else tokenScan (rest, b, star)
            end
      fun scan ([], best, star) = (best, star)
        | scan (g :: rest, best, star) =
            let
              val (gb, gstar) = tokenScan (#agents g, ~1, false)
              val best' =
                case best of
                  NONE => if gb >= 0 then SOME (gb, g) else NONE
                | SOME (bl, _) => if gb > bl then SOME (gb, g) else best
              val star' = case star of SOME _ => star
                                     | NONE => if gstar then SOME g else NONE
            in scan (rest, best', star') end
      val (best, star) = scan (gs, NONE, NONE)
    in
      case best of SOME (_, g) => SOME g | NONE => star
    end

  (* ---- path pattern matching ---- *)

  (* glob match: '*' matches any run; when `anchored`, the whole path must be
     consumed, otherwise a prefix suffices. *)
  fun globMatch (pat, path, anchored) =
    let
      val pn = String.size pat and sn = String.size path
      fun go (i, j) =
        if i >= pn then (not anchored) orelse j >= sn
        else
          case String.sub (pat, i) of
            #"*" =>
              let
                fun try k = if k > sn then false
                            else if go (i + 1, k) then true
                            else try (k + 1)
              in try j end
          | c => j < sn andalso String.sub (path, j) = c andalso go (i + 1, j + 1)
    in go (0, 0) end

  (* an empty pattern imposes no restriction (matches nothing). *)
  fun matches (pat, path) =
    if pat = "" then false
    else
      let
        val anchored = String.isSuffix "$" pat
        val p = if anchored then String.substring (pat, 0, String.size pat - 1) else pat
      in globMatch (p, path, anchored) end

  fun isAllowed (r : robots) {userAgent, path} =
    case selectGroup (#groups r) userAgent of
      NONE => true
    | SOME g =>
        let
          fun consider (rule, best) =
            let
              val (isAllow, pat) =
                case rule of Allow p => (true, p) | Disallow p => (false, p)
            in
              if not (matches (pat, path)) then best
              else
                let val len = String.size pat in
                  case best of
                    NONE => SOME (len, isAllow)
                  | SOME (bl, _) =>
                      if len > bl then SOME (len, isAllow)
                      else if len = bl andalso isAllow then SOME (len, true)
                      else best
                end
            end
          val best = List.foldl consider NONE (#rules g)
        in
          case best of NONE => true | SOME (_, isAllow) => isAllow
        end

  fun crawlDelay (r : robots) ua =
    case selectGroup (#groups r) ua of
      NONE => NONE
    | SOME g => #crawlDelay g
end
