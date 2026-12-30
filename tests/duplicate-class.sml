(* This must fail to type-check. Both setters consume the class slot. *)
open HTML HTMLAttrs
infix 6 %
val invalid : default_flow =
  P (Microformats2.classes [Microformats2.pName] % class "title", [TEXT "Name"])
