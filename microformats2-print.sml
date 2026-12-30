signature MICROFORMATS2_PRINT =
sig
  val toString : Microformats2.document -> string
  val output : TextIO.outstream * Microformats2.document -> unit
end

structure Microformats2Print : MICROFORMATS2_PRINT =
struct
  open Microformats2
  fun escape #"\"" = "\\\""
    | escape #"\\" = "\\\\"
    | escape #"\n" = "\\n"
    | escape #"\r" = "\\r"
    | escape #"\t" = "\\t"
    | escape c =
        if Char.ord c >= 32 then str c
        else "\\u00" ^ StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX (Char.ord c))
  fun quote s = "\"" ^ String.translate escape s ^ "\""
  fun array write xs = "[" ^ String.concatWith "," (map write xs) ^ "]"
  fun object pairs =
    let fun field (key, s) = quote key ^ ":" ^ s
    in "{" ^ String.concatWith "," (map field pairs) ^ "}" end
  fun optional key NONE = []
    | optional key (SOME s) = [(key, quote s)]
  fun table write pairs = object (map (fn (key, x) => (key, write x)) pairs)

  fun fields (ITEM {types, id, properties, children}) =
    [("type", array quote types)] @ optional "id" id @
    [("properties", table (array property) properties)] @
    (if null children then [] else [("children", array item children)])
  and item i = object (fields i)
  and property (STRING s) = quote s
    | property (IMAGE {value, alt}) = object [("value", quote value), ("alt", quote alt)]
    | property (MARKUP {value, html}) = object [("value", quote value), ("html", quote html)]
    | property (NESTED {item, value}) =
        let val extra =
              case value of
                MARKUP {value, html} => [("value", quote value), ("html", quote html)]
              | other => [("value", property other)]
        in object (fields item @ extra) end
  fun relURL ({rels, hreflang, media, title, mimeType, text} : rel_url) =
    object ([("rels", array quote rels)] @ optional "hreflang" hreflang @
            optional "media" media @ optional "title" title @ optional "type" mimeType @
            optional "text" text)
  fun toString {items, rels, relUrls} =
    object [("items", array item items), ("rels", table (array quote) rels),
            ("rel-urls", table relURL relUrls)]
  fun output (out, document) = TextIO.output (out, toString document)
end
