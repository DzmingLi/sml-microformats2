structure MF = Microformats2

val review : HTML.default_flow =
  let
    open HTML HTMLAttrs
    infix 6 %
  in
    ARTICLE (MF.classes [MF.hEntry],
      [H1 (MF.classes [MF.pName], [TEXT "Reading Middlemarch"]),
       A (MF.classes [MF.uUrl] % href "/posts/reading-middlemarch/", [TEXT "Permalink"]),
       A (MF.classes [MF.pAuthor, MF.hCard, MF.CSS "byline"] % href "/lee/",
          [TEXT "Lee"]),
       TIME (MF.classes [MF.dtPublished] % datetime "2026-04-12", "April 12"),
       A (MF.classes [MF.uReviewOf] % href "/books/middlemarch/", [TEXT "Middlemarch"]),
       P (MF.classes [MF.eContent], [TEXT "The town feels like a character."])])
  end

val () =
  case Microformats2Parser.fromNode (SOME "https://example.org/posts/") review of
    SOME doc => (Microformats2Print.output (TextIO.stdOut, doc); print "\n")
  | NONE => raise Fail "Cannot read the rendered entry"
