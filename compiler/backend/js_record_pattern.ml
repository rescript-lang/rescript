open J

(* Count references in the final JS, including captured ones. Looking for a
   later use in the tail of each block separately would be quadratic. Raw JS
   can refer to a binding by name, including from a nested function. *)
type usage = {mutable count: int; opaque: bool ref}

let count_reads block =
  let reads = Hash_ident.create 32 in
  let super = Js_record_fold.super in
  let self =
    {
      super with
      vident =
        (fun _ opaque (Id id | Qualified ({id}, _)) ->
          (match Hash_ident.find_opt reads id with
          | None -> Hash_ident.add reads id {count = 1; opaque}
          | Some use -> use.count <- use.count + 1);
          opaque);
      expression =
        (fun self opaque e ->
          match e.expression_desc with
          | Fun _ ->
            let nested = super.expression self (ref false) e in
            if !nested then opaque := true;
            opaque
          | Raw_js_code _ ->
            opaque := true;
            opaque
          | _ -> super.expression self opaque e);
    }
  in
  ignore (self.block self (ref false) block);
  reads

let uses reads id =
  match Hash_ident.find_opt (Lazy.force reads) id with
  | Some {count; opaque} when not !opaque -> count
  | _ -> 0

(* Only adjacent, live initializers. Never look through a guard, another
   declaration, or a call. The order here is the emitted read order, not the
   order of the fields in the record type. *)
let binding (s : statement) =
  match s with
  | {
   statement_desc =
     Variable
       {
         ident;
         property = Strict | StrictOpt | Alias;
         ident_info = {used_stats};
         value =
           Some
             ({
                expression_desc =
                  Static_index
                    ( {expression_desc = Var (Id source); comment = None},
                      label,
                      Some _ );
                comment = None;
              } as value);
       };
   comment = None;
  }
    when used_stats <> Dead_pure
         && used_stats <> Dead_non_pure
         && used_stats <> Exported ->
    Some (source, label, ident, value)
  | _ -> None

(* Prefer shorthand properties. In particular, do not turn a sequence of
   variant payload accesses into a pattern of renamed [_0], [_1], ... . *)
let rec fields source acc = function
  | s :: tail as body -> (
    match binding s with
    | Some (id, label, name, _) when Ident.same source id && label = name.name
      ->
      fields source ((label, name, s.source_loc) :: acc) tail
    | _ -> (acc, body))
  | [] -> (acc, [])

(* An ES namespace access is a binding lookup. A CommonJS export, a method
   or a global may run a getter before the first argument is evaluated. *)
let direct_callee ~esm params (e : expression) =
  match e.expression_desc with
  | Var (Id id) -> List.exists (Ident.same id) params
  | Var (Qualified ({dynamic_import = false}, _)) -> esm
  | _ -> false

(* The last field may already have inlined into the first argument. Take
   just that read, leaving e.g. the length lookup where it was. *)
let first_argument ~esm params source = function
  | ({
       statement_desc =
         Exp ({expression_desc = Call (callee, arg :: args, info)} as call);
     } as s)
    :: tail
    when direct_callee ~esm params callee -> (
    let read =
      match arg.expression_desc with
      | Length e -> e
      | _ -> arg
    in
    match read.expression_desc with
    | Static_index
        ({expression_desc = Var (Id id); comment = None}, label, Some _)
      when Ident.same source id
           && Js_dump_property.obj_property_no_need_quot label ->
      let name = Ext_ident.create_tmp ~name:label () in
      let var = {read with expression_desc = Var (Id name)} in
      let arg =
        if read == arg then var else {arg with expression_desc = Length var}
      in
      let call =
        {call with expression_desc = Call (callee, arg :: args, info)}
      in
      Some
        ( (label, name, read.source_loc),
          {s with statement_desc = Exp call} :: tail )
    | _ -> None)
  | _ -> None

(* Only move a prefix of the body, and only for one parameter: moving
   several groups would impose parameter order on the field reads. *)
let parameter ~esm reads params body =
  match body with
  | [] -> None
  | first :: _ -> (
    match binding first with
    | Some (source, label, name, _)
      when label = name.name && List.exists (Ident.same source) params ->
      let rev, tail = fields source [] body in
      let n = List.length rev in
      let count = uses reads source in
      if n >= 2 && count = n then Some (source, List.rev rev, tail)
      else if count = n + 1 then
        Option.map
          (fun (field, tail) -> (source, List.rev (field :: rev), tail))
          (first_argument ~esm params source tail)
      else None
    | _ -> None)

(* Keep the payload read inside its branch, and only remove its temporary
   when all its uses are the immediately following field bindings. *)
let local reads first rest =
  match binding first with
  | Some (_, _, source, value) -> (
    match fields source [] rest with
    | (_ :: _ :: _ as rev), tail when uses reads source = List.length rev ->
      Some (List.rev rev, value, tail)
    | _ -> None)
  | None -> None
