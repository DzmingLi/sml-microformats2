signature MICROFORMATS2 =
sig
  (* Supply a suffix to H, P, U, DT or E. CSS adds a presentation class
     to the same attribute without weakening HTMLAttrs.class. *)
  datatype token = H of string | P of string | U of string | DT of string
                 | E of string | VALUE | VALUE_TITLE | CSS of string
  exception InvalidClass of string
  val fromString : string -> token option
  val toString : token -> string
  val classes : token list ->
    ('free * 'id * 'title * 'hidden * 'lang * 'nonce * 'direction * 'slot,
     'used * 'id * 'title * 'hidden * 'lang * 'nonce * 'direction * 'slot,
     'free, 'used, 'labels, 'states, 'specific, 'tag, 'placement) HTMLAttrs.common_attrs

  val hCard : token
  val hEntry : token
  val hFeed : token
  val hEvent : token
  val hCite : token
  val pName : token
  val pAuthor : token
  val pSummary : token
  val pCategory : token
  val uReviewOf : token
  val uUrl : token
  val uPhoto : token
  val uUid : token
  val dtPublished : token
  val dtUpdated : token
  val eContent : token

  datatype item = ITEM of {types : string list, id : string option,
                           properties : (string * value list) list, children : item list}
  and value = STRING of string
            | IMAGE of {value : string, alt : string}
            | MARKUP of {value : string, html : string}
            | NESTED of {item : item, value : value}
  type rel_url = {rels : string list, hreflang : string option, media : string option,
                  title : string option, mimeType : string option, text : string option}
  type document = {items : item list, rels : (string * string list) list,
                   relUrls : (string * rel_url) list}

  val hasType : item -> string -> bool
  val values : item -> string -> value list
  val text : value -> string
  val first : item -> string -> string option
end

structure Microformats2 : MICROFORMATS2 =
struct
  datatype token = H of string | P of string | U of string | DT of string
                 | E of string | VALUE | VALUE_TITLE | CSS of string
  exception InvalidClass of string

  fun isToken s = s <> "" andalso
    not (CharVector.exists (Char.contains " \t\r\n\f\000") s)
  (* Only the optional vendor component can contain digits. *)
  fun validName s =
    let fun letters part = part <> "" andalso CharVector.all Char.isLower part
        fun vendor c = Char.isLower c orelse Char.isDigit c
    in case String.fields (fn c => c = #"-") s of
         [name] => letters name
       | first :: rest => first <> "" andalso CharVector.all vendor first andalso List.all letters rest
       | [] => false
    end

  (* Reviews are entries with a review-of URL. *)
  fun supported prefix name =
    validName name andalso (prefix <> "h-" orelse name <> "review")

  fun fromString "value" = SOME VALUE
    | fromString "value-title" = SOME VALUE_TITLE
    | fromString s =
        let fun suffix n make =
              let val name = String.extract (s, n, NONE)
              in if supported (String.substring (s, 0, n)) name then SOME (make name) else NONE end
        in if String.isPrefix "h-" s then suffix 2 H
           else if String.isPrefix "p-" s then suffix 2 P
           else if String.isPrefix "u-" s then suffix 2 U
           else if String.isPrefix "dt-" s then suffix 3 DT
           else if String.isPrefix "e-" s then suffix 2 E
           else if isToken s then SOME (CSS s) else NONE
        end

  fun prefix kind name =
    if supported kind name then kind ^ name else raise InvalidClass (kind ^ name)
  fun toString (H name) = prefix "h-" name
    | toString (P name) = prefix "p-" name
    | toString (U name) = prefix "u-" name
    | toString (DT name) = prefix "dt-" name
    | toString (E name) = prefix "e-" name
    | toString VALUE = "value"
    | toString VALUE_TITLE = "value-title"
    | toString (CSS s) = if isToken s then s else raise InvalidClass s

  fun classes tokens = HTMLAttrs.class (String.concatWith " " (map toString tokens))

  val hCard = H "card"
  val hEntry = H "entry"
  val hFeed = H "feed"
  val hEvent = H "event"
  val hCite = H "cite"
  val pName = P "name"
  val pAuthor = P "author"
  val pSummary = P "summary"
  val pCategory = P "category"
  val uReviewOf = U "review-of"
  val uUrl = U "url"
  val uPhoto = U "photo"
  val uUid = U "uid"
  val dtPublished = DT "published"
  val dtUpdated = DT "updated"
  val eContent = E "content"

  datatype item = ITEM of {types : string list, id : string option,
                           properties : (string * value list) list, children : item list}
  and value = STRING of string
            | IMAGE of {value : string, alt : string}
            | MARKUP of {value : string, html : string}
            | NESTED of {item : item, value : value}
  type rel_url = {rels : string list, hreflang : string option, media : string option,
                  title : string option, mimeType : string option, text : string option}
  type document = {items : item list, rels : (string * string list) list,
                   relUrls : (string * rel_url) list}

  fun hasType (ITEM {types, ...}) name = List.exists (fn t => t = name) types
  fun values (ITEM {properties, ...}) key =
    case List.find (fn (k, _) => key = k) properties of SOME (_, xs) => xs | NONE => []
  fun text (STRING s) = s
    | text (IMAGE {value, ...}) = value
    | text (MARKUP {value, ...}) = value
    | text (NESTED {value, ...}) = text value
  fun first item key = case values item key of [] => NONE | v :: _ => SOME (text v)
end
