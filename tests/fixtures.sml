(* Read a manifest of file paths and write one JSON result per fixture. *)
val () =
  let
    fun parse line =
      let val file = String.translate (fn #"\n" => "" | c => str c) line
          val url = if String.isSubstring "microformats-v2-unit/" file
                    then "http://example.test" else "http://example.com/"
          val input = TextIO.openIn file
          val doc = Microformats2Parser.parseStream (SOME url) input before TextIO.closeIn input
      in case doc of
           NONE => "null"
         | SOME result => Microformats2Print.toString result
      end
    val files = TextIO.openIn "manifest"
    val out = TextIO.openOut "actual.jsonl"
    fun next () =
      case TextIO.inputLine files of
        NONE => ()
      | SOME path => (TextIO.output (out, parse path ^ "\n"); next ())
  in next (); TextIO.closeIn files; TextIO.closeOut out end
