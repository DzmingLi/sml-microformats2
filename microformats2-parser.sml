signature MICROFORMATS2_PARSER =
sig
  type document = Microformats2.document
  (* Supply the document URL when parsing relative links. No I/O is
     performed except for reading the supplied stream to EOF. *)
  val fromParseTree : string option -> HTMLParser.parsetree -> document
  val parseStream : string option -> TextIO.instream -> document option
  val fromString : string -> document option
  val fromStringAt : string -> string -> document option
  val fromHTML : string option -> HTML.html -> document option
  val fromNode : string option -> HTML.default_flow -> document option
end

structure Microformats2Parser : MICROFORMATS2_PARSER =
struct
  open Microformats2
  datatype parsetree = datatype HTMLParser.parsetree
  val trim = MF2URL.trim
  val words = String.tokens (Char.contains " \t\r\n\f")
  fun member (s : string) = List.exists (fn key => s = key)
  fun find fields (key : string) = Option.map #2 (List.find (fn (k, _) => key = k) fields)
  fun attr (Element (_, attrs, _)) key = find attrs key
    | attr (Text _) _ = NONE
  fun attribute node key = getOpt (attr node key, "")
  fun tag (Element (name, _, _)) = name | tag _ = ""
  fun children (Element ("template", _, _)) = []
    | children (Element (_, _, xs)) = xs
    | children _ = []
  fun elements node = List.filter (fn child => tag child <> "" andalso tag child <> "template") (children node)
  fun only [x] = SOME x | only _ = NONE
  fun nonempty "" = NONE | nonempty s = SOME s
  fun otherwise (SOME x) _ = SOME x | otherwise NONE next = next ()
  fun uniqueSorted names =
    let
      fun insert (name, []) = [name]
        | insert (name, all as x :: xs) =
            case String.compare (name, x) of
              LESS => name :: all | EQUAL => all | GREATER => x :: insert (name, xs)
    in List.foldl insert [] names end

  (* Accumulate in reverse document order. Property values may repeat. *)
  fun update (key : string) f [] = [(key, f NONE)]
    | update key f ((entry as (k, v)) :: rest) =
        if key = k then (k, f (SOME v)) :: rest else entry :: update key f rest
  fun add key value = update key (fn old => value :: getOpt (old, []))
  fun inOrder pairs = map (fn (k, xs) => (k, rev xs)) pairs

  fun tokens node = List.mapPartial Microformats2.fromString (words (attribute node "class"))
  fun rootNames names =
    uniqueSorted (List.mapPartial (fn H n => SOME ("h-" ^ n) | _ => NONE) names)
  fun propertyName (P s) = SOME s | propertyName (U s) = SOME s
    | propertyName (DT s) = SOME s | propertyName (E s) = SOME s
    | propertyName _ = NONE
  (* Preserve repeated property occurrences in source order. *)
  fun properties names = List.filter (isSome o propertyName) names

  fun findBase node =
    let fun search [] = NONE
          | search (first :: rest) = otherwise (findBase first) (fn () => search rest)
    in if tag node = "base" then attr node "href" else search (children node) end

  (* Plain text, embedded content and implied names use different
     replacement rules for an image with no alternative text. *)
  datatype images = Ignore | Alt | AltOrSrc
  fun textContent resolve mode node =
    let
      fun collect (Text s) = s
        | collect (node as Element (name, _, xs)) =
            case name of
              "script" => "" | "style" => "" | "template" => ""
            | "img" =>
                let fun spaced value = " " ^ value ^ " "
                in case (mode, attr node "alt", attr node "src") of
                     (Ignore, _, _) => ""
                   | (Alt, SOME alt, _) => alt
                   | (AltOrSrc, SOME alt, _) => spaced alt
                   | (AltOrSrc, NONE, SOME src) => spaced (resolve src)
                   | _ => ""
                end
            | _ => String.concat (map collect xs)
    in String.concat (map collect (children node)) end
  fun content resolve mode node = trim (textContent resolve mode node)

  (* Serialize the children of an e-* property from the syntax tree.
     Its markup may contain elements outside the typed HTML subset. *)
  fun innerHTML resolve node =
    let
      val void = ["area","base","br","col","embed","hr","img","input","link","meta","source","track","wbr"]
      val raw = ["script","style","iframe","xmp","noembed","noframes","plaintext"]
      val escapeText = String.translate
        (fn #"&" => "&amp;" | #"<" => "&lt;" | #">" => "&gt;" | c => str c)
      val escapeAttr = String.translate
        (fn #"&" => "&amp;" | #"\"" => "&quot;" | c => str c)
      fun field (key, s) =
        let val url = member key ["href","src","poster","data","cite","action","formaction"]
            val value = if url andalso not (String.isPrefix "#" s) then resolve s else s
        in " " ^ key ^ "=\"" ^ escapeAttr value ^ "\"" end
      fun write parent (Text s) = if member parent raw then s else escapeText s
        | write _ (Element (name, attrs, xs)) =
            let val start = "<" ^ name ^ String.concat (map field attrs) ^ ">"
            in if member name void then start
               else start ^ String.concat (map (write name) xs) ^ "</" ^ name ^ ">"
            end
    in trim (String.concat (map (write (tag node)) (children node))) end

  (* A value marker consumes its subtree. Do not borrow a value from a
     different property or a nested microformat. *)
  fun valueParts resolve dated node =
    let
      fun value child =
        let val fallback = fn () => content resolve Ignore child
            fun from key = case attr child key of SOME s => s | NONE => fallback ()
        in case tag child of
             "img" => attribute child "alt"
           | "area" => attribute child "alt"
           | "abbr" => from "title"
           | "data" => from "value"
           | name => if dated andalso member name ["time","ins","del"]
                     then from "datetime" else fallback ()
        end
      fun visit (Text _, acc) = acc
        | visit (Element ("template", _, _), acc) = acc
        | visit (child, acc) =
            let val names = tokens child
            in if List.exists (fn t => t = VALUE_TITLE) names then attribute child "title" :: acc
               else if List.exists (fn t => t = VALUE) names then value child :: acc
               else if List.exists (fn H _ => true | t => isSome (propertyName t)) names then acc
               else List.foldl visit acc (children child)
            end
    in rev (List.foldl visit [] (children node)) end

  fun image resolve node src =
    case attr node "alt" of
      NONE => STRING (resolve src)
    | SOME alt => IMAGE {value=resolve src, alt=alt}

  fun extract resolve inherited node kind =
    let
      val name = tag node
      fun field tags key = if member name tags then attr node key else NONE
      fun textOrField rules mode =
        let fun lookup [] = content resolve mode node
              | lookup ((tags, key) :: rest) =
                  case field tags key of SOME s => s | NONE => lookup rest
        in lookup rules end
      fun plain () =
        case valueParts resolve false node of
          [] => textOrField [(["abbr","link"], "title"), (["data","input"], "value"),
                             (["img","area"], "alt")] AltOrSrc
        | xs => String.concat xs
      fun dateTime () =
        case MF2DateTime.combine inherited (valueParts resolve true node) of
          SOME s => s
        | NONE => textOrField [(["time","ins","del"], "datetime"), (["abbr"], "title"),
                               (["data","input"], "value")] Ignore
      fun url () =
        let fun address s = STRING (resolve s)
        in case (field ["a","area","link"] "href",
                 field ["img","audio","video","source","iframe"] "src",
                 field ["video"] "poster", field ["object"] "data") of
             (SOME s, _, _, _) => address s
           | (_, SOME s, _, _) => if name = "img" then image resolve node s else address s
           | (_, _, SOME s, _) => address s
           | (_, _, _, SOME s) => address s
           | _ =>
               address (case valueParts resolve false node of
                          [] => textOrField [(["abbr"], "title"), (["data","input"], "value")] Ignore
                        | xs => String.concat xs)
        end
    in
      case kind of
        P _ => STRING (plain ())
      | U _ => url ()
      | DT _ => STRING (dateTime ())
      | E _ => MARKUP {value=content resolve AltOrSrc node, html=innerHTML resolve node}
      | _ => raise Fail "Expected a microformats2 property"
    end

  (* A sole child can supply an implied value through one wrapper.
     Photo and URL candidates instead have to be unique by tag name. *)
  fun implied resolve node =
    let
      val direct = elements node
      val child = only direct
      val grandchildren = case child of NONE => [] | SOME n => elements n
      fun nameAttr n =
        case tag n of
          "img" => attr n "alt" | "area" => attr n "alt"
        | "abbr" => attr n "title" | _ => NONE
      fun fromOnly nodes = Option.mapPartial (fn n => Option.mapPartial nonempty (nameAttr n)) (only nodes)
      fun impliedName () =
        case otherwise (nameAttr node) (fn () => otherwise (fromOnly direct) (fn () => fromOnly grandchildren)) of
          SOME s => STRING (trim s)
        | NONE => STRING (content resolve Alt node)
      fun candidate n =
        case tag n of
          "img" => Option.map (image resolve n) (attr n "src")
        | "object" => Option.map (STRING o resolve) (attr n "data")
        | "a" => Option.map (STRING o resolve) (attr n "href")
        | "area" => Option.map (STRING o resolve) (attr n "href")
        | _ => NONE
      fun search tags =
        let fun byTag _ [] = NONE
              | byTag nodes (t :: rest) =
                  otherwise (Option.mapPartial candidate (only (List.filter (fn n => tag n = t) nodes)))
                            (fn () => byTag nodes rest)
        in otherwise (byTag [node] tags)
             (fn () => otherwise (byTag direct tags) (fn () => byTag grandchildren tags)) end
    in {name=impliedName, photo=fn () => search ["img","object"], url=fn () => search ["a","area"]} end

  (* Keep the property prefix until nested values and implied properties
     have been resolved. A u-name does not supply a nested p-name. *)
  fun parseItems resolve tree =
    let
      fun parseItem node types =
        let
          val entries = ref []
          val nested = ref []
          val hasNested = ref false
          val startDate = ref NONE
          fun record kind value =
            (case kind of
               DT "start" => if isSome (!startDate) then () else startDate := MF2DateTime.dateOf (text value)
             | _ => ();
             entries := (kind, value) :: !entries)
          fun read child kind =
            extract resolve (case kind of DT "end" => !startDate | _ => NONE) child kind
          fun visit (Text _) = ()
            | visit (Element ("template", _, _)) = ()
            | visit child =
              let val names = tokens child
                  val fields = properties names
              in case rootNames names of
                   [] => (List.app (fn kind => record kind (read child kind)) fields;
                          List.app visit (children child))
                 | roots =>
                     let
                       val () = hasNested := true
                       val (item, preferred) = parseItem child roots
                       fun asProperty kind =
                         let val preferredValue =
                               case kind of P _ => preferred pName | U _ => preferred uUrl | _ => NONE
                             (* A url explicitly marked as a different kind
                                cannot supply the nested item's address. *)
                             val value =
                               case (preferredValue, kind) of
                                 (SOME v, _) => v
                               | (NONE, U _) =>
                                   if null (values item "url") then read child kind
                                   else extract MF2URL.trim NONE child kind
                               | _ => read child kind
                         in record kind (NESTED {item=item, value=value}) end
                     in if null fields then nested := item :: !nested
                        else List.app asProperty fields
                     end
              end
          val () = List.app visit (children node)
          val explicit = !entries
          fun any pred = List.exists (fn (kind, _) => pred kind) explicit
          fun missing key = not (any (fn t => propertyName t = SOME key))
          val () =
            if !hasNested then ()
            else
              let val {name, photo, url} = implied resolve node
              in
                if missing "name" andalso not (any (fn P _ => true | E _ => true | _ => false))
                then record pName (name ()) else ();
                if any (fn U _ => true | _ => false) then ()
                else (if missing "photo" then Option.app (record uPhoto) (photo ()) else ();
                      if missing "url" then Option.app (record uUrl) (url ()) else ())
              end
          val ordered = rev (!entries)
          fun preferred t = Option.map #2 (List.find (fn (kind, _) => t = kind) ordered)
          fun collect ((kind, v), acc) =
            case propertyName kind of SOME key => add key v acc | NONE => acc
          val fields = inOrder (List.foldl collect [] ordered)
          val item = ITEM {types=types, id=nonempty (attribute node "id"),
                           properties=fields, children=rev (!nested)}
        in (item, preferred) end

      fun walk (Text _, acc) = acc
        | walk (Element ("template", _, _), acc) = acc
        | walk (node, acc) =
            case rootNames (tokens node) of
              [] => List.foldl walk acc (children node)
            | roots => #1 (parseItem node roots) :: acc
    in rev (walk (tree, [])) end

  fun parseRels resolve tree =
    let
      val relations = ref []
      val urls = ref []
      fun link node href =
        let
          val names = words (attribute node "rel")
          val url = resolve href
          fun addRel name =
            let fun insert old =
                  let val xs = getOpt (old, [])
                  in if member url xs then xs else url :: xs end
            in relations := update name insert (!relations) end
          fun merge old =
            let
              fun keep select next = otherwise (Option.mapPartial select old) next
              fun field select key = keep select (fn () => attr node key)
              val existing = case old of NONE => [] | SOME (info : rel_url) => #rels info
            in
              {rels=uniqueSorted (names @ existing), hreflang=field #hreflang "hreflang",
               media=field #media "media", title=field #title "title", mimeType=field #mimeType "type",
               text=keep #text (fn () => nonempty (textContent resolve Ignore node))}
            end
        in if null names then ()
           else (List.app addRel names; urls := update url merge (!urls))
        end
      fun visit node =
        if tag node = "template" then ()
        else (if member (tag node) ["a","area","link"] then Option.app (link node) (attr node "href") else ();
              List.app visit (children node))
      val () = visit tree
    in (inOrder (!relations), !urls) end

  fun fromParseTree base tree =
    let val context = case findBase tree of SOME url => SOME (MF2URL.resolve base url) | NONE => base
        val resolve = MF2URL.resolve context
        val (rels, relUrls) = parseRels resolve tree
    in {items=parseItems resolve tree, rels=rels, relUrls=relUrls} end

  fun parseStream base input =
    Option.map (fromParseTree base) (HTMLParser.parseStream input)
  fun parse base source =
    let val input = TextIO.openString source
    in parseStream base input before TextIO.closeIn input
       handle ex => (TextIO.closeIn input; raise ex) end
  fun fromString source = parse NONE source
  fun fromStringAt url source = parse (SOME url) source
  fun fromHTML base doc = parse base (HTMLPrint.toString doc)
  fun fromNode base node = parse base (HTMLPrint.render node)
end
