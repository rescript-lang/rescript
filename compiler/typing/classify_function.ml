(* Copyright (C) 2020- Hongbo Zhang, Authors of ReScript
 * 
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * In addition to the permissions granted to you by the LGPL, you may combine
 * or link a "work that uses the Library" with a publicly distributed version
 * of this file to produce a combined library or application, then distribute
 * that combined work under the terms of your choosing, with no requirement
 * to comply with the obligations normally placed on you by section 4 of the
 * LGPL version 3 (or the corresponding section of a later version of the LGPL
 * should you choose to use a later version).
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 * 
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA. *)

(* Whether the code is a literal. [undefined] is a variable, which other code
   can shadow, so it counts only with [~undefined:true]. *)
let rec is_obj_literal ~undefined (x : _ Flow_ast.Expression.t) : bool =
  match snd x with
  | Identifier (_, {name = "undefined"}) -> undefined
  | StringLiteral _ | BooleanLiteral _ | NullLiteral _ | NumberLiteral _
  | BigIntLiteral _ | RegExpLiteral _ | ModuleRefLiteral _ ->
    true
  (* Negating anything but a number converts it to a primitive first, which
     can run code or throw. *)
  | Unary {operator = Minus; argument = _, (NumberLiteral _ | BigIntLiteral _)}
    ->
    true
  | Object {properties} -> List.for_all (is_literal_kv ~undefined) properties
  | Array {elements} ->
    List.for_all
      (fun x ->
        match x with
        | Flow_ast.Expression.Array.Expression x -> is_obj_literal ~undefined x
        | _ -> false)
      elements
  | _ -> false

and is_literal_kv ~undefined (x : _ Flow_ast.Expression.Object.property) =
  match x with
  | Property
      ( _,
        Init
          {
            key =
              StringLiteral _ | NumberLiteral _ | BigIntLiteral _ | Identifier _;
            value;
          } ) ->
    is_obj_literal ~undefined value
  (* A computed key runs code. Methods, accessors and spreads are not
     literals. *)
  | Property (_, Init {key = Computed _ | PrivateName _})
  | Property (_, (Method _ | Get _ | Set _))
  | SpreadProperty _ ->
    false

let classify_exp (prog : _ Flow_ast.Expression.t) : Js_raw_info.exp =
  match prog with
  | ( _,
      Function
        {
          id = _;
          params = _, {params};
          async = false;
          generator = false;
          predicate = None;
        } ) ->
    Js_function {arity = List.length params; arrow = false}
  | ( _,
      ArrowFunction
        {
          id = None;
          params = _, {params};
          async = false;
          generator = false;
          predicate = None;
        } ) ->
    Js_function {arity = List.length params; arrow = true}
  | _, StringLiteral {comments}
  | _, BooleanLiteral {comments}
  | _, NullLiteral comments
  | _, NumberLiteral {comments}
  | _, BigIntLiteral {comments}
  | _, RegExpLiteral {comments}
  | _, ModuleRefLiteral {comments} ->
    let comment =
      match comments with
      | None -> None
      | Some {leading = [(_, {kind = Block; text = comment})]} ->
        Some ("/*" ^ comment ^ "*/")
      | Some {leading = [(_, {kind = Line; text = comment})]} ->
        Some ("//" ^ comment)
      | Some _ -> None
    in
    Js_literal {comment; reads_undefined = false}
  | _, _ ->
    if is_obj_literal ~undefined:true prog then
      Js_literal
        {
          comment = None;
          reads_undefined = not (is_obj_literal ~undefined:false prog);
        }
    else Js_exp_unknown
  | exception _ -> Js_exp_unknown

(* Parses [code] as an expression. Besides the tree and the errors, it gives
   whether a line comment runs to the end of [code]: whether the last comment
   the lexer recorded is a line comment that starts after the last token. A
   "//" in a string, a template or a regular expression is not a comment, and
   a line comment ends at any line terminator. Code that the parser rejects
   counts as ending in one, and so does code without a token, which does not
   parse as an expression. *)
let parse_exp (code : string) =
  let open Parser_flow in
  let env = Parser_env.init_env None code in
  let prog, errors = do_parse env Parse.expression false in
  let last_token = Parser_env.last_loc env in
  (* The comments before the end of the input reach [Parser_env.comments]
     when the end is eaten *)
  Parser_env.Eat.token env;
  let ends_in_line_comment =
    errors <> []
    ||
    match (Parser_env.comments env, last_token) with
    | (loc, {Flow_ast.Comment.kind = Line}) :: _, Some last ->
      Loc.pos_cmp loc.start last._end >= 0
    | _ -> false
  in
  (prog, errors, ends_in_line_comment)

let classify ?(check : (Location.t * int) option) (source : string) :
    Js_raw_info.exp =
  let prog, errors, _ = parse_exp source in
  match (check, errors) with
  | Some (loc, offset), _ :: _ ->
    Bs_flow_ast_utils.check_flow_errors ~loc ~offset ~source errors;
    Js_exp_unknown
  | Some _, [] | None, [] -> classify_exp prog
  | None, _ :: _ -> Js_exp_unknown

let rec pattern_names acc ((_, pattern) : (_, _) Flow_ast.Pattern.t) =
  match pattern with
  | Identifier {name = _, {name}} -> name :: acc
  | Object {properties} ->
    List.fold_left
      (fun acc (property : (_, _) Flow_ast.Pattern.Object.property) ->
        match property with
        | Property (_, {pattern}) -> pattern_names acc pattern
        | RestElement (_, {argument}) -> pattern_names acc argument)
      acc properties
  | Array {elements} ->
    List.fold_left
      (fun acc (element : (_, _) Flow_ast.Pattern.Array.element) ->
        match element with
        | Element (_, {argument}) | RestElement (_, {argument}) ->
          pattern_names acc argument
        | Hole _ -> acc)
      acc elements
  | Expression _ -> acc

let declarator_names acc
    ({declarations} : (_, _) Flow_ast.Statement.VariableDeclaration.t) =
  List.fold_left
    (fun acc
         ((_, {id}) :
           (_, _) Flow_ast.Statement.VariableDeclaration.Declarator.t) ->
      pattern_names acc id)
    acc declarations

(* [var] declarations nested in a statement are hoisted out of blocks, loops
   and other statements, but not out of functions. *)
let rec hoisted_vars acc ((_, statement) : (_, _) Flow_ast.Statement.t) =
  let var_names acc
      (declaration : (_, _) Flow_ast.Statement.VariableDeclaration.t) =
    match declaration.kind with
    | Var -> declarator_names acc declaration
    | Let | Const -> acc
  in
  let block acc ((_, {body}) : _ * (_, _) Flow_ast.Statement.Block.t) =
    List.fold_left hoisted_vars acc body
  in
  match statement with
  | VariableDeclaration declaration -> var_names acc declaration
  | Block {body} -> List.fold_left hoisted_vars acc body
  | If {consequent; alternate} -> (
    let acc = hoisted_vars acc consequent in
    match alternate with
    | Some (_, {body}) -> hoisted_vars acc body
    | None -> acc)
  | For {init; body} ->
    let acc =
      match init with
      | Some (InitDeclaration (_, declaration)) -> var_names acc declaration
      | Some (InitExpression _) | None -> acc
    in
    hoisted_vars acc body
  | ForIn {left = LeftDeclaration (_, declaration); body}
  | ForOf {left = LeftDeclaration (_, declaration); body} ->
    hoisted_vars (var_names acc declaration) body
  | ForIn {left = LeftPattern _; body}
  | ForOf {left = LeftPattern _; body}
  | While {body}
  | DoWhile {body}
  | Labeled {body}
  | With {body} ->
    hoisted_vars acc body
  | Try {block = try_block; handler; finalizer} -> (
    let acc = block acc try_block in
    let acc =
      match handler with
      | Some (_, {body}) -> block acc body
      | None -> acc
    in
    match finalizer with
    | Some finalizer -> block acc finalizer
    | None -> acc)
  | Switch {cases} ->
    List.fold_left
      (fun acc ((_, {consequent}) : (_, _) Flow_ast.Statement.Switch.Case.t) ->
        List.fold_left hoisted_vars acc consequent)
      acc cases
  | _ -> acc

(* The names a toplevel statement of a raw program declares in the scope the
   program is placed in: its declarations, and the [var] declarations nested
   in it. *)
let rec statement_names acc ((_, statement) as st : (_, _) Flow_ast.Statement.t)
    =
  match statement with
  | FunctionDeclaration {id = Some (_, {name})}
  | ClassDeclaration {id = Some (_, {name})} ->
    name :: acc
  | VariableDeclaration declaration -> declarator_names acc declaration
  | ImportDeclaration {default; specifiers} -> (
    let acc =
      match default with
      | Some {identifier = _, {name}} -> name :: acc
      | None -> acc
    in
    match specifiers with
    | Some (ImportNamespaceSpecifier (_, (_, {name}))) -> name :: acc
    | Some (ImportNamedSpecifiers specifiers) ->
      List.fold_left
        (fun acc
             ({local; remote} :
               (_, _) Flow_ast.Statement.ImportDeclaration.named_specifier) ->
          let _, {Flow_ast.Identifier.name} =
            match local with
            | Some local -> local
            | None -> remote
          in
          name :: acc)
        acc specifiers
    | None -> acc)
  | ExportNamedDeclaration {declaration = Some declaration}
  | ExportDefaultDeclaration {declaration = Declaration declaration} ->
    statement_names acc declaration
  | _ -> hoisted_vars acc st

let classify_program (prog : _ Flow_ast.Program.t) : Js_raw_info.stmt =
  match prog with
  | _loc, {statements = []} -> Js_stmt_comment
  | _loc, {statements} ->
    Js_stmt_unknown {declared = List.fold_left statement_names [] statements}
(* we can also analayze throw
   x.x pure access
*)
