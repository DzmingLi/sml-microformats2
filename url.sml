(* RFC 3986 section 5. Keep an absent query distinct from a trailing "?".
   Without an absolute base, preserve relative references as supplied. *)
structure MF2URL =
struct
  fun trim s =
    let val space = Char.contains " \t\r\n\f"
    in Substring.string (Substring.dropr space (Substring.dropl space (Substring.full s))) end

  fun split delimiter s =
    let val (left, right) = Substring.splitl (fn c => c <> delimiter) (Substring.full s)
    in (Substring.string left,
        if Substring.isEmpty right then NONE else SOME (Substring.string (Substring.triml 1 right)))
    end
  fun scheme s =
    case split #":" s of
      (name, SOME _) => size name > 0 andalso Char.isAlpha (String.sub (name, 0)) andalso
                        CharVector.all (fn c => Char.isAlphaNum c orelse Char.contains "+-." c) name
    | _ => false

  fun parts s =
    let val (withoutHash, fragment) = split #"#" s
        val (address, query) = split #"?" withoutHash
        val (protocol, rest) =
          if scheme address then
            let val (name, tail) = split #":" address in (name ^ ":", valOf tail) end
          else ("", address)
        val (authority, path) =
          if String.isPrefix "//" rest then
            let val (host, tail) = split #"/" (String.extract (rest, 2, NONE))
            in ("//" ^ host, case tail of SOME path => "/" ^ path | NONE => "") end
          else ("", rest)
    in (protocol, authority, path, query, fragment) end

  fun directory path =
    Substring.string (#1 (Substring.splitr (fn c => c <> #"/") (Substring.full path)))

  fun clean path =
    let
      fun pop [] = [] | pop (_ :: rest) = rest
      fun build [] acc = rev acc
        | build ["."] acc = rev ("" :: acc)
        | build [".."] acc = rev ("" :: pop acc)
        | build ("." :: rest) acc = build rest acc
        | build (".." :: rest) acc = build rest (pop acc)
        | build (part :: rest) acc = build rest (part :: acc)
    in case String.fields (fn c => c = #"/") path of
         "" :: rest => "/" ^ String.concatWith "/" (build rest [])
       | parts => String.concatWith "/" (build parts [])
    end

  fun suffix prefix NONE = "" | suffix prefix (SOME s) = prefix ^ s
  fun resolve base reference =
    let val refURL = trim reference
    in case base of
         NONE => refURL
       | SOME url =>
         let val (protocol, host, path, query, _) = parts (trim url)
             val (own, authority, relative, search, fragment) = parts refURL
             val same = authority = "" andalso relative = ""
             val parent = if host <> "" andalso path = "" then "/" else directory path
             val target =
               if same then path
               else if authority <> "" orelse String.isPrefix "/" relative then clean relative
               else clean (parent ^ relative)
         in if own <> "" orelse protocol = "" then refURL
            else protocol ^ (if authority = "" then host else authority) ^ target ^
                 suffix "?" (if same andalso not (isSome search) then query else search) ^
                 suffix "#" fragment
         end
    end
end
