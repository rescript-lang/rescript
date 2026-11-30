(* The warning state of the bindings of [@inline] values: their [@warning]
   and [@warnerror], and a [@@warning] above them. *)

(* [record_binding attributes inner_attributes ids] records, if the binding
   or its expression is [@inline], the warning state inside the binding's
   [attributes] and those of its expression for the identifiers [ids ()]
   binds. *)
val record_binding :
  Parsetree.attributes -> Parsetree.attributes -> (unit -> Ident.t list) -> unit

(* [report id f] runs [f], which reports warning 113 for [id], in the
   warning state of [id]'s binding. *)
val report : Ident.t -> (unit -> unit) -> unit
