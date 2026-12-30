structure Parser = Microformats2Parser
structure MF = Microformats2

val () =
  let
    open MF
    fun check label ok = if ok then () else raise Fail label
    fun require (SOME x) = x | require NONE = raise Fail "unexpected parse failure"
    fun items source = #items (require (Parser.fromString source))
    fun one [x] = x | one _ = raise Fail "expected a single item"
    val base = SOME "https://example.org/notes/post?draft"
    val author =
      let open HTML HTMLAttrs
          infix 6 %
      in A (MF.classes [MF.pAuthor, MF.hCard, MF.CSS "byline"] % href "../lee/",
            [TEXT "A & B"])
      end
    val node : HTML.default_flow =
      HTML.ARTICLE (HTMLAttrs.% (classes [hEntry], HTMLAttrs.id "note"),
        [HTML.H1 (classes [pName], [HTML.TEXT "Test"]), author])
    val doc = HTML.HTML (HTMLAttrs.noAttrs,
      HTML.HEAD (HTMLAttrs.noAttrs, [HTML.TITLE (HTMLAttrs.noAttrs, "Notes")]),
      HTML.BODY (HTMLAttrs.noAttrs, [node]))
    val result = require (Parser.fromHTML base doc)
    val entry = one (#items result)
    val () = check "typed node and typed document" (Parser.fromNode base node = SOME result)
    val () = check "typed attributes" (String.isSubstring "class=\"p-author h-card byline\""
                                        (HTMLPrint.render node))
    val () = check "root" (hasType entry "h-entry" andalso first entry "name" = SOME "Test")
    val () = check "author URL does not leak" (first entry "url" = NONE)
    val () = case (entry, values entry "author") of
        (ITEM {id=SOME "note", children=[], ...}, [NESTED {item, value=STRING "A & B"}]) =>
          check "author" (hasType item "h-card" andalso first item "url" = SOME "https://example.org/lee/")
      | _ => raise Fail "missing nested author"
    val () = check "vendor" (fromString "u-42-example" = SOME (U "42-example"))
    val () = check "invalid property" (fromString "p-" = NONE andalso fromString "h-A" = NONE)
    val () = check "invalid CSS token"
      ((toString (CSS "a b"); false) handle InvalidClass _ => true)
    val () = check "invalid property token"
      ((toString (P "bad-name2"); false) handle InvalidClass _ => true)
    val () = check "no legacy roots"
      (null (items "<div class=vcard><b class=fn>Old</b></div><div class=hentry>Old</div>"))
    val () = check "review-of token" (toString uReviewOf = "u-review-of"
                                      andalso fromString "u-review-of" = SOME uReviewOf)
    val () = check "no separate review root" (null (items "<div class=h-review>Old</div>"))
    val () = check "unsupported root"
      ((toString (H "review"); false) handle InvalidClass _ => true)
    val review = one (#items (require (Parser.fromStringAt "https://example.org/reviews/"
      ("<article class='h-entry h-review'><a class=u-url href='one'>Review</a>" ^
       "<a class='u-review-of' href='../book'>Book</a></article>"))))
    val () = check "review and subject have separate URLs"
      (hasType review "h-entry" andalso not (hasType review "h-review")
       andalso first review "review-of" = SOME "https://example.org/book"
       andalso first review "url" = SOME "https://example.org/reviews/one")
    val modern = one (items
      ("<div class='h-entry h-entry h-cite hentry'><i class='entry-title'>Old</i>" ^
       "<span class='p-name'>New</span><span class='author vcard'><b class=fn>Old</b></span>" ^
       "<span class='p-category p-category'>A</span><span class=p-category>A</span>" ^
       "<span class='p-rating'>4</span><div class=h-card>Child</div></div>"))
    val () = check "modern properties only"
      (values modern "name" = [STRING "New"] andalso null (values modern "author")
       andalso values modern "category" = [STRING "A", STRING "A", STRING "A"]
       andalso first modern "rating" = SOME "4")
    val () = case modern of
        ITEM {types=["h-cite", "h-entry"], children=[child], ...} =>
          check "standalone child" (first child "name" = SOME "Child")
      | _ => raise Fail "child scope"
    val feed = one (items
      ("<ul class=h-feed><li class=h-entry><p class=p-name>One" ^
       "<li class=h-entry><p class=p-name>Two</ul>"))
    val () = case feed of
        ITEM {children=[a,b], ...} => check "feed order"
          (first a "name" = SOME "One" andalso first b "name" = SOME "Two")
      | _ => raise Fail "omitted end tags in a feed"
    val card = one (items "<a class=h-card href='/a'><img src='x.jpg' alt='Lee'></a>")
    val () = check "implied properties without a base"
      (first card "name" = SOME "Lee" andalso first card "url" = SOME "/a" andalso
       values card "photo" = [IMAGE {value="x.jpg", alt="Lee"}])
    val source =
      "<base href='../home/'><base href='https://ignored.invalid/'>" ^
      "<template><a rel=tag class=h-card href='/template'>Ignore</a></template>" ^
      "<article class=h-entry><p class='e-content'>Hi &amp; <a href='x'>you</a>.</p>" ^
      "<a class=u-url href='?id=2#here'>Read</a>" ^
      "<img class=u-photo src='//cdn.example.org/p.jpg' alt=''></article>" ^
      "<a href='info' rel='me author me' title='First'>Lee</a>" ^
      "<link href='info' rel='me' title='Second' hreflang=en>"
    val {items=posts, rels, relUrls} = require (Parser.fromStringAt (require base) source)
    val post = one posts
    val info = "https://example.org/home/info"
    val () = check "URL resolution"
      (first post "url" = SOME "https://example.org/home/?id=2#here" andalso
       values post "photo" = [IMAGE {value="https://cdn.example.org/p.jpg", alt=""}])
    val () = check "rich content" (values post "content" =
      [MARKUP {value="Hi & you.", html="Hi &amp; <a href=\"https://example.org/home/x\">you</a>."}])
    val () = check "rel deduplication" (rels = [("me",[info]), ("author",[info])])
    val () = case relUrls of
        [(url,{rels=["author","me"], title=SOME "First", text=SOME "Lee", hreflang=SOME "en", ...})] =>
          check "rel URL" (url = info)
      | _ => raise Fail "rel metadata"
    val event = one (items
      ("<div class=h-event><span class=dt-start><time class=value datetime=2026-06-01>June</time>" ^
       "<i class=value>2:30pm</i><b class=value-title title='+05:30'></b></span>" ^
       "<span class=dt-end><i class=value>4pm</i></span></div>"))
    val () = check "value class dates"
      (first event "start" = SOME "2026-06-01 14:30+0530" andalso
       first event "end" = SOME "2026-06-01 16:00")
    val tree = HTMLParser.Element ("span", [("class", "h-card")], [HTMLParser.Text "Ada"])
    val () = check "parse tree"
      (first (one (#items (Parser.fromParseTree NONE tree))) "name" = SOME "Ada")
    val () = check "empty document" (Microformats2Print.toString (require (Parser.fromString "<p>plain</p>")) =
      "{\"items\":[],\"rels\":{},\"rel-urls\":{}}")
    val () = check "JSON escaping" (String.isSubstring "\\\"\\\\\\n\\t\\u0001"
      (Microformats2Print.toString (Parser.fromParseTree NONE
        (HTMLParser.Element ("b", [("class","h-card")], [HTMLParser.Text "\"\\\n\t\001"])))))
    val input = TextIO.openString "<p class=h-card title='missing"
    val () = check "lexical error" (Parser.parseStream NONE input = NONE andalso TextIO.endOfStream input)
  in TextIO.closeIn input end
