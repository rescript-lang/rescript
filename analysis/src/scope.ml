type item = Shared_types.Scope_types.item

type t = item list

open Shared_types.Scope_types

let create () : t = []
let add_constructor ~name ~loc x = Constructor (name, loc) :: x
let add_field ~name ~loc x = Field (name, loc) :: x
let add_module ~name ~loc x = Module (name, loc) :: x
let add_open ~lid x =
  Open (Utils.flatten_long_ident lid @ ["place holder"]) :: x
let add_value ~name ~loc ?context_path x =
  Value (name, loc, context_path, x) :: x
let add_type ~name ~loc x = Type (name, loc) :: x
let add_include ~name ~loc x = Include (name, loc) :: x
let add_jsx_config ~module_ ~elements x = Jsx_config {module_; elements} :: x

let iter_values_before_first_open f x =
  let rec loop items =
    match items with
    | Value (s, loc, context_path, scope) :: rest ->
      f s loc context_path scope;
      loop rest
    | Open _ :: _ -> ()
    | _ :: rest -> loop rest
    | [] -> ()
  in
  loop x

let iter_values_after_first_open f x =
  let rec loop found_open items =
    match items with
    | Value (s, loc, context_path, scope) :: rest ->
      if found_open then f s loc context_path scope;
      loop found_open rest
    | Open _ :: rest -> loop true rest
    | _ :: rest -> loop found_open rest
    | [] -> ()
  in
  loop false x

let iter_constructors_before_first_open f x =
  let rec loop items =
    match items with
    | Constructor (s, loc) :: rest ->
      f s loc;
      loop rest
    | Open _ :: _ -> ()
    | _ :: rest -> loop rest
    | [] -> ()
  in
  loop x

let iter_constructors_after_first_open f x =
  let rec loop found_open items =
    match items with
    | Constructor (s, loc) :: rest ->
      if found_open then f s loc;
      loop found_open rest
    | Open _ :: rest -> loop true rest
    | _ :: rest -> loop found_open rest
    | [] -> ()
  in
  loop false x

let iter_types_before_first_open f x =
  let rec loop items =
    match items with
    | Type (s, loc) :: rest ->
      f s loc;
      loop rest
    | Open _ :: _ -> ()
    | _ :: rest -> loop rest
    | [] -> ()
  in
  loop x

let iter_types_after_first_open f x =
  let rec loop found_open items =
    match items with
    | Type (s, loc) :: rest ->
      if found_open then f s loc;
      loop found_open rest
    | Open _ :: rest -> loop true rest
    | _ :: rest -> loop found_open rest
    | [] -> ()
  in
  loop false x

let iter_modules_before_first_open f x =
  let rec loop items =
    match items with
    | Module (s, loc) :: rest ->
      f s loc;
      loop rest
    | Open _ :: _ -> ()
    | _ :: rest -> loop rest
    | [] -> ()
  in
  loop x

let iter_modules_after_first_open f x =
  let rec loop found_open items =
    match items with
    | Module (s, loc) :: rest ->
      if found_open then f s loc;
      loop found_open rest
    | Open _ :: rest -> loop true rest
    | _ :: rest -> loop found_open rest
    | [] -> ()
  in
  loop false x

let iter_includes f x =
  let rec loop items =
    match items with
    | [] -> ()
    | Include (s, loc) :: rest ->
      f s loc;
      loop rest
    | _ :: rest -> loop rest
  in
  loop x

(* [full] with the JSX library that the [@@jsxConfig]s in scope set, of which
   the last one is the first in the list. Everything that is looked up for a
   position needs it, so apply it as soon as the scope is known. *)
let apply_jsx_config x (full : Shared_types.full) =
  let package =
    List.fold_right
      (fun item package ->
        match item with
        | Jsx_config {module_; elements} ->
          Shared_types.configure_jsx ~module_ ~elements package
        | _ -> package)
      x full.package
  in
  {full with package}

let get_raw_opens x =
  x
  |> List.filter_map (function
    | Open path -> Some path
    | _ -> None)
