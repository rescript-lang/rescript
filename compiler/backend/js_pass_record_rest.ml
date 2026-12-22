module E = Js_exp_make
module S = Js_stmt_make
open J

(* [let name = c.name; let {name: _, ...rest} = c] reads [c.name] twice. A read
   of an excluded field in the declarations right before the rest becomes a
   binding of the rest's destructuring: [let {name, ...rest} = c]. Reads of the
   source anywhere else stay reads of the source, as it may be written in
   between. *)

(* The binding made by [statement] when it reads an excluded field of the
   rest's source that is not [bound] yet, and nothing else. *)
let field_binding ~source ~fields ~bound statement =
  match (statement, source.expression_desc) with
  | ( {
        statement_desc =
          Variable
            {
              ident;
              property = Strict | StrictOpt | Alias;
              value =
                Some
                  {
                    expression_desc =
                      Static_index ({expression_desc = Var read}, label, _);
                  };
            };
        comment = None;
      },
      Var source )
    when Js_op_util.same_vident read source
         && List.exists
              (fun {record_rest_label; record_rest_ident} ->
                record_rest_label = label && record_rest_ident = None)
              fields
         && not (List.mem_assoc label bound) ->
    Some (label, ident)
  | _ -> None

(* An excluded field that isn't bound gets a placeholder name, so that the rest
   object leaves it out. *)
let name_unbound_fields fields =
  List.mapi
    (fun i field ->
      match field.record_rest_ident with
      | Some _ -> field
      | None ->
        let ident = Ext_ident.create ("__unused" ^ string_of_int i) in
        {field with record_rest_ident = Some ident})
    fields

(* [reads] are the declarations before a rest, last one first. Gives the fields
   of the rest with the bindings the declarations make, and the remaining
   declarations, which stay before the rest. Only the reads right before the
   rest become bindings: the rest's destructuring runs the getters of the
   source after any other read, which may run a getter itself, so a read
   cannot move past another one. *)
let bind_fields ~source ~fields reads =
  let rec bind bound = function
    | read :: rest_reads as reads -> (
      match field_binding ~source ~fields ~bound read with
      | Some binding -> bind (binding :: bound) rest_reads
      | None -> (bound, List.rev reads))
    | [] -> (bound, [])
  in
  let bound, before = bind [] reads in
  (* The destructuring reads its fields in the order it lists them, so the
     fields whose reads it takes over come first, in the order of those reads,
     which is that of [bound]. The other fields follow in their order, as the
     destructuring read them after those reads. *)
  let bound_fields =
    List.map
      (fun (record_rest_label, ident) ->
        {record_rest_label; record_rest_ident = Some ident})
      bound
  in
  let others =
    List.filter
      (fun {record_rest_label} -> not (List.mem_assoc record_rest_label bound))
      fields
  in
  (name_unbound_fields (bound_fields @ others), before)

let pass =
  let super = Js_record_map.super in
  (* [reads] are the declarations before the statements, last one first, that
     only read a variable, so that those right before a rest can become
     bindings of its destructuring. *)
  let rec block (self : Js_record_map.iter) reads = function
    | ({
         statement_desc =
           Variable
             ({
                value =
                  Some
                    ({expression_desc = Record_rest (fields, source)} as value);
              } as variable);
       } as statement)
      :: tail ->
      let source = self.expression self source in
      let fields, before = bind_fields ~source ~fields reads in
      let value =
        Some {value with expression_desc = Record_rest (fields, source)}
      in
      before
      @ {statement with statement_desc = Variable {variable with value}}
        :: block self [] tail
    | ({
         statement_desc = Return ({expression_desc = Record_rest _} as rest_expr);
       } as statement)
      :: tail ->
      let rest = Ext_ident.create "rest" in
      block self reads
        (S.define_variable ~kind:Strict rest rest_expr
        :: {statement with statement_desc = Return (E.var rest)}
        :: tail)
    | ({
         statement_desc =
           Variable
             {
               property = Strict | StrictOpt | Alias;
               value =
                 Some
                   {
                     expression_desc =
                       Static_index ({expression_desc = Var _}, _, _);
                   };
             };
       } as statement)
      :: tail ->
      block self (statement :: reads) tail
    | statement :: tail ->
      List.rev_append reads (self.statement self statement :: block self [] tail)
    | [] -> List.rev reads
  in
  {super with block = (fun self statements -> block self [] statements)}

(* Most programs have no rest: those are left alone rather than rebuilt *)
let has_record_rest (program : J.program) =
  let super = Js_record_iter.super in
  let self =
    {
      super with
      expression =
        (fun self e ->
          match e.expression_desc with
          | Record_rest _ -> raise_notrace Exit
          | _ -> super.expression self e);
    }
  in
  match self.program self program with
  | () -> false
  | exception Exit -> true

let program program =
  if has_record_rest program then pass.program pass program else program
