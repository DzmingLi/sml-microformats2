(* Only combine dates assembled with the value class pattern. Ordinary
   datetime attributes retain their original precision and spelling. *)
structure MF2DateTime =
struct
  val trim = MF2URL.trim
  fun digits n s = size s = n andalso CharVector.all Char.isDigit s
  fun pad s = StringCvt.padLeft #"0" 2 s
  fun number s = if size s > 0 andalso size s <= 2 andalso CharVector.all Char.isDigit s
                 then Int.fromString s else NONE
  fun date s =
    case String.fields (fn c => c = #"-") s of
      [year, month, day] => digits 4 year andalso digits 2 month andalso digits 2 day
    | [year, ordinal] => digits 4 year andalso digits 3 ordinal
    | _ => false

  fun zone "Z" = SOME "Z"
    | zone "z" = SOME "Z"
    | zone s =
        if s = "" orelse not (Char.contains "+-" (String.sub (s, 0))) then NONE
        else
          let
            val offset = String.extract (s, 1, NONE)
            (* Keep a signed zero offset distinct from Z. Use the
               compact value-class spelling for nonzero offsets. *)
            fun format h m =
              case (number h, number m) of
                (SOME hours, SOME minutes) =>
                  if hours <= 23 andalso minutes < 60 andalso size m = 2
                  then SOME (String.substring (s, 0, 1) ^ pad h ^
                             (if hours = 0 andalso minutes = 0 then ":" else "") ^ m)
                  else NONE
              | _ => NONE
          in case String.fields (fn c => c = #":") offset of
               [h, m] => format h m
             | [hm] => if size hm <= 2 then format hm "00"
                       else format (String.substring (hm, 0, size hm - 2))
                                   (String.extract (hm, size hm - 2, NONE))
             | _ => NONE
          end

  fun clock s =
    let
      val lower = String.map Char.toLower s
      val marker = List.find (fn suffix => String.isSuffix suffix lower) ["am","pm","a.m.","p.m."]
      val raw = trim (String.substring (s, 0, size s - size (getOpt (marker, ""))))
      fun part n limit = digits 2 n andalso getOpt (number n, 99) <= limit
      fun format h m seconds =
        case number h of
          NONE => NONE
        | SOME hour =>
          if not (part m 59) orelse hour > 24 orelse
             (isSome marker andalso (hour < 1 orelse hour > 12)) then NONE
          else
            let val hours =
                  case marker of
                    NONE => hour
                  | SOME meridiem => hour mod 12 + (if String.isPrefix "p" meridiem then 12 else 0)
            in SOME (pad (Int.toString hours) ^ ":" ^ m ^ seconds) end
    in
      case String.fields (fn c => c = #":") raw of
        [h] => if isSome marker then format h "00" "" else NONE
      | [h, m] => format h m ""
      | [h, m, sec] => if part sec 60 then format h m (":" ^ sec) else NONE
      | _ => NONE
    end

  fun splitDate s =
    let val (head, tail) = Substring.splitl (not o Char.contains "Tt ") (Substring.full s)
    in if date (Substring.string head)
       then (SOME (Substring.string head), trim (Substring.string (Substring.triml 1 tail)))
       else (NONE, s)
    end
  fun dateOf s = #1 (splitDate (trim s))

  fun combine inherited parts =
    let
      fun prefer (SOME x) _ = SOME x | prefer NONE y = y
      fun add (part, (day, time, offset)) =
        let val (d, rest) = splitDate (trim part)
            val (t, z) = Substring.splitl (not o Char.contains "+-Zz") (Substring.full rest)
            val hour = trim (Substring.string t)
            val value = clock hour
            val tz = if hour = "" orelse isSome value then zone (Substring.string z) else NONE
          (* A combined fragment is indivisible. A later time cannot
             attach its offset to the time already chosen. *)
        in if (isSome d andalso isSome day) orelse (isSome value andalso isSome time)
           then (day, time, offset)
           else (prefer day d, prefer time value, prefer offset tz)
        end
      val (day, time, offset) = List.foldl add (NONE, NONE, NONE) parts
      val d = if isSome time then prefer day inherited else day
    in
      case (d, time) of
        (NONE, NONE) => NONE
      | (SOME date, NONE) => SOME date
      | (_, SOME t) => SOME ((case d of SOME date => date ^ " " | NONE => "") ^ t ^ getOpt (offset, ""))
    end
end
