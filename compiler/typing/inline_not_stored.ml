(* Warning 113 is reported where the .cmj is built, after type checking,
   when the warning scopes of a binding and of [@@warning] are gone. The type
   checker records here the warning state of each [@inline] binding, whose
   [@inline] may be on the binding or on its expression, so the warning is
   reported, or not, and made an error, or not, as it would have been there. *)
let states_key =
  Request_local.new_key (fun () : (Ident.t, Warnings.state) Hashtbl.t ->
      Hashtbl.create 1)

let has_inline (attributes : Parsetree.attributes) =
  List.exists
    (fun (({txt}, _) : Parsetree.attribute) -> txt = "inline")
    attributes

let record_binding (attributes : Parsetree.attributes)
    (inner_attributes : Parsetree.attributes) ids =
  if has_inline attributes || has_inline inner_attributes then
    (* Type checking applied these scopes already and reported what they
       report, such as [@ppwarning] or a malformed [@warning]; here they are
       only read. *)
    let state =
      Warnings.without_warnings (fun () ->
          Builtin_attributes.warning_scope ~ppwarning:false attributes
            (fun () ->
              Builtin_attributes.warning_scope ~ppwarning:false inner_attributes
                Warnings.backup))
    in
    List.iter
      (fun id -> Hashtbl.replace (Domain.DLS.get states_key) id state)
      (ids ())

let report (id : Ident.t) report =
  match Hashtbl.find_opt (Domain.DLS.get states_key) id with
  | None -> report ()
  | Some state ->
    let outside = Warnings.backup () in
    Warnings.restore state;
    Fun.protect ~finally:(fun () -> Warnings.restore outside) report
