(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Format
open Asttypes
open Lambda

let rec struct_const ppf = function
  | Const_int n -> fprintf ppf "%ld" n
  | Const_char i -> fprintf ppf "%s" (Pprintast.string_of_int_as_char i)
  | Const_string s -> fprintf ppf "%S" s
  | Const_float f -> fprintf ppf "%s" f
  | Const_bigint (sign, n) -> fprintf ppf "%sn" (Bigint_utils.to_string sign n)
  | Const_constructor {name} -> fprintf ppf "%s" name
  | Const_polyvar name -> fprintf ppf "`%s" name
  | Const_module_alias -> fprintf ppf "module_alias"
  | Const_assertfalse -> fprintf ppf "assertfalse"
  | Const_js_null -> fprintf ppf "null"
  | Const_some c -> fprintf ppf "some(%a)" struct_const c
  | Const_js_undefined {is_unit = true} -> fprintf ppf "unit"
  | Const_js_undefined {is_unit = false} -> fprintf ppf "undefined"
  | Const_block (tag_info, []) ->
    let tag = Lambda.tag_label_of_tag_info tag_info in
    fprintf ppf "[%s]" tag
  | Const_block (tag_info, sc1 :: scl) ->
    let tag = Lambda.tag_label_of_tag_info tag_info in
    let sconsts ppf scl =
      List.iter (fun sc -> fprintf ppf "@ %a" struct_const sc) scl
    in
    fprintf ppf "@[<1>[%s:@ @[%a%a@]]@]" tag struct_const sc1 sconsts scl
  | Const_js_false -> fprintf ppf "false"
  | Const_js_true -> fprintf ppf "true"

(* let block_shape ppf shape = match shape with
   | None | Some [] -> ()
   | Some l when List.for_all ((=) Pgenval) l -> ()
   | Some [elt] ->
       Format.fprintf ppf " (%s)" (field_kind elt)
   | Some (h :: t) ->
       Format.fprintf ppf " (%s" (field_kind h);
       List.iter (fun elt ->
           Format.fprintf ppf ",%s" (field_kind elt))
         t;
       Format.fprintf ppf ")" *)

let str_of_field_info (fld_info : Lambda.field_dbg_info) =
  match fld_info with
  | Fld_module {name}
  | Fld_record {name}
  | Fld_record_inline {name}
  | Fld_record_extension {name} ->
    name
  | Fld_tuple -> "[]"
  | Fld_poly_var_tag -> "`"
  | Fld_poly_var_content -> "#"
  | Fld_extension -> "ext"
  | Fld_variant -> "var"
  | Fld_cons -> "cons"
let print_taginfo ppf = function
  | Blk_extension -> fprintf ppf "ext"
  | Blk_record_ext {fields = ss} ->
    fprintf ppf "[%s]" (String.concat ";" (Array.to_list ss))
  | Blk_tuple -> fprintf ppf "tuple"
  | Blk_constructor {name; num_nonconst} ->
    fprintf ppf "%s/%i" name num_nonconst
  | Blk_poly_var -> fprintf ppf "polyvar"
  | Blk_record {fields = ss; array} ->
    fprintf ppf "%s[%s]"
      (if array then "array" else "")
      (String.concat ";" (List.map fst (Array.to_list ss)))
  | Blk_module ss -> fprintf ppf "[%s]" (String.concat ";" ss)
  | Blk_module_export _ -> fprintf ppf "module/exports"
  | Blk_record_inlined {fields = ss} ->
    fprintf ppf "[%s]" (String.concat ";" (List.map fst (Array.to_list ss)))

(* Every comparison prints its operand kind, so [Pintcomp], [Pjscomp],
   [Pstringcomp] and friends stay distinguishable. *)
let comparison ppf kind (cmp : Lambda.comparison) =
  let op =
    match cmp with
    | Ceq -> "=="
    | Cneq -> "!="
    | Clt -> "<"
    | Cle -> "<="
    | Cgt -> ">"
    | Cge -> ">="
  in
  fprintf ppf "%s[%s]" op kind

let primitive ppf = function
  | Pdebugger -> fprintf ppf "debugger"
  | Ptypeof -> fprintf ppf "typeof"
  | Psome -> fprintf ppf "some"
  | Psome_not_nest -> fprintf ppf "some_not_nest"
  | Pnot_nested_option -> fprintf ppf "#not_nested_option"
  | Pmakeblock taginfo ->
    let what =
      if Lambda.mutable_flag_of_tag_info taginfo = Immutable then "makeblock"
      else "makemutable"
    in
    fprintf ppf "%s %a" what print_taginfo taginfo
  | Pfield (n, fld) -> fprintf ppf "field:%s/%i" (str_of_field_info fld) n
  | Psetfield (n, _) -> fprintf ppf "setfield %i" n
  | Pduprecord -> fprintf ppf "duprecord"
  | Precord_rest excluded ->
    fprintf ppf "record_rest(%s)" (String.concat ", " excluded)
  | Pjs_call {prim_name} -> fprintf ppf "js_call[%s]" prim_name
  | Pjsx {jsx_name; jsx_multi; jsx_fragment; jsx_spread; jsx_props; jsx_key} ->
    fprintf ppf "jsx[%s%s%s%s%s%s]" jsx_name
      (if jsx_multi then " multi" else "")
      (if jsx_fragment then " fragment" else "")
      (if jsx_spread then " spread" else "")
      (String.concat ""
         (List.map
            (fun (name, optional) -> " " ^ name ^ if optional then "?" else "")
            jsx_props))
      (if jsx_key then " key" else "")
  | Pjs_object_create _ -> fprintf ppf "js_obj_create"
  | Pjs_object_get name -> fprintf ppf "js_object_get[%s]" name
  | Pjs_object_set name -> fprintf ppf "js_object_set[%s]" name
  | Praise -> fprintf ppf "raise"
  | Pobjcomp cmp -> comparison ppf "obj" cmp
  | Pobjorder -> fprintf ppf "compare"
  | Pobjmin -> fprintf ppf "min"
  | Pobjmax -> fprintf ppf "max"
  | Pobjtag -> fprintf ppf "tag"
  | Pobjsize -> fprintf ppf "length"
  | Psequand -> fprintf ppf "&&"
  | Psequor -> fprintf ppf "||"
  | Pnot -> fprintf ppf "not"
  | Pboolcomp cmp -> comparison ppf "bool" cmp
  | Pboolorder -> fprintf ppf "compare"
  | Pboolmin -> fprintf ppf "min"
  | Pboolmax -> fprintf ppf "max"
  | Pnegint -> fprintf ppf "~-"
  | Paddint -> fprintf ppf "+"
  | Psubint -> fprintf ppf "-"
  | Pmulint -> fprintf ppf "*"
  | Pdivint -> fprintf ppf "/"
  | Pmodint -> fprintf ppf "mod"
  | Ppowint -> fprintf ppf "**"
  | Pandint -> fprintf ppf "and"
  | Porint -> fprintf ppf "or"
  | Pxorint -> fprintf ppf "xor"
  | Pnotint -> fprintf ppf "~~"
  | Plslint -> fprintf ppf "lsl"
  | Plsrint -> fprintf ppf "lsr"
  | Pasrint -> fprintf ppf "asr"
  | Pintcomp cmp -> comparison ppf "int" cmp
  | Pintorder -> fprintf ppf "compare"
  | Pintmin -> fprintf ppf "min"
  | Pintmax -> fprintf ppf "max"
  | Pintoffloat -> fprintf ppf "int_of_float"
  | Pfloatofint -> fprintf ppf "float_of_int"
  | Pnegfloat -> fprintf ppf "~-."
  | Paddfloat -> fprintf ppf "+."
  | Psubfloat -> fprintf ppf "-."
  | Pmulfloat -> fprintf ppf "*."
  | Pdivfloat -> fprintf ppf "/."
  | Pmodfloat -> fprintf ppf "mod"
  | Ppowfloat -> fprintf ppf "**"
  | Pfloatcomp cmp -> comparison ppf "float" cmp
  | Pfloatorder -> fprintf ppf "compare"
  | Pfloatmin -> fprintf ppf "min"
  | Pfloatmax -> fprintf ppf "max"
  | Pnegbigint -> fprintf ppf "~-"
  | Paddbigint -> fprintf ppf "+"
  | Psubbigint -> fprintf ppf "-"
  | Pmulbigint -> fprintf ppf "*"
  | Ppowbigint -> fprintf ppf "**"
  | Pandbigint -> fprintf ppf "and"
  | Porbigint -> fprintf ppf "or"
  | Pxorbigint -> fprintf ppf "xor"
  | Pnotbigint -> fprintf ppf "~~"
  | Plslbigint -> fprintf ppf "lsl"
  | Pasrbigint -> fprintf ppf "asr"
  | Pdivbigint -> fprintf ppf "/"
  | Pmodbigint -> fprintf ppf "mod"
  | Pbigintcomp cmp -> comparison ppf "bigint" cmp
  | Pbigintorder -> fprintf ppf "compare"
  | Pbigintmin -> fprintf ppf "min"
  | Pbigintmax -> fprintf ppf "max"
  | Pstringlength -> fprintf ppf "string.length"
  | Pstringrefu -> fprintf ppf "string.unsafe_get"
  | Pstringrefs -> fprintf ppf "string.get"
  | Pstringcomp cmp -> comparison ppf "string" cmp
  | Pstringorder -> fprintf ppf "compare"
  | Pstringmin -> fprintf ppf "min"
  | Pstringmax -> fprintf ppf "max"
  | Pstringadd -> fprintf ppf "string.concat"
  | Parraylength -> fprintf ppf "array.length"
  | Pmakearray -> fprintf ppf "makearray"
  | Parrayrefu -> fprintf ppf "array.unsafe_get"
  | Parraysetu -> fprintf ppf "array.unsafe_set"
  | Parrayrefs -> fprintf ppf "array.get"
  | Pmakelist -> fprintf ppf "makelist"
  | Pmakedict -> fprintf ppf "makedict"
  | Pdict_spread -> fprintf ppf "dict.spread"
  | Parray_spread -> fprintf ppf "array.spread"
  | Plist_spread -> fprintf ppf "list.spread"
  | Pdict_has -> fprintf ppf "dict.has"
  | Pis_null -> fprintf ppf "is_null"
  | Pis_null_undefined -> fprintf ppf "isnullable"
  | Pcreate_extension s -> fprintf ppf "extension[%s]" s
  | Pawait -> fprintf ppf "await"
  | Pimport (Import_module {module_; path}) ->
    fprintf ppf "import[%s]" (String.concat "." (Ident.name module_ :: path))
  | Pimport (Import_external {module_ = {bundle}; path}) ->
    fprintf ppf "import[%s]" (String.concat "." (bundle :: path))
  | Pinit_mod -> fprintf ppf "#init_mod"
  | Pupdate_mod -> fprintf ppf "#update_mod"
  | Phash -> fprintf ppf "hash"
  | Phash_mixint -> fprintf ppf "hash_mix_int"
  | Phash_mixstring -> fprintf ppf "hash_mix_string"
  | Phash_finalmix -> fprintf ppf "hash_final_mix"
  | Pjscomp cmp -> comparison ppf "js" cmp
  | Pnull_to_opt -> fprintf ppf "null_to_opt"
  | Pnull_undefined_to_opt -> fprintf ppf "nullable_to_opt"
  | Pis_not_none -> fprintf ppf "#is_not_none"
  | Pval_from_option -> fprintf ppf "#val_from_option"
  | Pval_from_option_not_nest -> fprintf ppf "#val_from_option_not_nest"
  | Pis_poly_var_block -> fprintf ppf "#is_poly_var_block"
  | Praw_js_code _ -> fprintf ppf "raw_js_code"
  | Pjs_fn_method -> fprintf ppf "#fn_method"
  (* Debug-only dump, exercised solely under -drawlambda/-dlambda. *)
  | Ptagged_template _ -> fprintf ppf "#tagged_template" [@coverage off]
  | Ptemplate _ -> fprintf ppf "#template" [@coverage off]

let function_attribute ppf {inline; is_a_functor; return_unit} =
  if is_a_functor then fprintf ppf "is_a_functor@ ";
  if return_unit then fprintf ppf "void@ ";
  match inline with
  | Default_inline -> ()
  | Always_inline -> fprintf ppf "always_inline@ "
  | Never_inline -> fprintf ppf "never_inline@ "

let rec lam ppf = function
  | Lvar id -> Ident.print ppf id
  | Lglobal_module id -> fprintf ppf "global %a" Ident.print id
  | Lconst cst -> struct_const ppf cst
  | Lapply ap ->
    let lams ppf largs = List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
    let mark = if ap.ap_result_not_nested then " #result_not_nested" else "" in
    let tailcall = if Option.is_some ap.ap_tailcall then " #tailcall" else "" in
    fprintf ppf "@[<2>(apply%s%s@ %a%a)@]" mark tailcall lam ap.ap_func lams
      ap.ap_args
  | Lfunction {params; body; attr} ->
    let pr_params ppf params =
      List.iter (fun param -> fprintf ppf "@ %a" Ident.print param) params
    in
    fprintf ppf "@[<2>(function%a@ %a%a)@]" pr_params params function_attribute
      attr lam body
  | Llet (str, id, arg, body) ->
    let kind = function
      | Alias -> "a"
      | Strict -> ""
      | StrictOpt -> "o"
      | Variable -> "v"
    in
    let rec letbody = function
      | Llet (str, id, arg, body) ->
        fprintf ppf "@ @[<2>%a =%s@ %a@]" Ident.print id (kind str) lam arg;
        letbody body
      | expr -> expr
    in
    fprintf ppf "@[<2>(let@ @[<hv 1>(@[<2>%a =%s@ %a@]" Ident.print id
      (kind str) lam arg;
    let expr = letbody body in
    fprintf ppf ")@]@ %a)@]" lam expr
  | Lletrec (id_arg_list, body) ->
    let bindings ppf id_arg_list =
      let spc = ref false in
      List.iter
        (fun (id, l) ->
          if !spc then fprintf ppf "@ " else spc := true;
          fprintf ppf "@[<2>%a@ %a@]" Ident.print id lam l)
        id_arg_list
    in
    fprintf ppf "@[<2>(letrec@ (@[<hv 1>%a@])@ %a)@]" bindings id_arg_list lam
      body
  | Lprim {primitive = prim; args = largs; loc = _} ->
    let lams ppf largs = List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
    fprintf ppf "@[<2>(%a%a)@]" primitive prim lams largs
  | Lswitch (larg, sw) ->
    let switch ppf sw =
      let spc = ref false in
      List.iter
        (fun (key, l, _) ->
          if !spc then fprintf ppf "@ " else spc := true;
          match key with
          | Switch_int ordinal ->
            fprintf ppf "@[<hv 1>case int %i:@ %a@]" ordinal lam l
          | Switch_constructor (Constant {name}) ->
            fprintf ppf "@[<hv 1>case constructor %S:@ %a@]" name lam l
          | Switch_constructor (Block _) -> assert false)
        sw.sw_consts;
      List.iter
        (fun (key, l, _) ->
          if !spc then fprintf ppf "@ " else spc := true;
          match key with
          | Switch_int ordinal ->
            fprintf ppf "@[<hv 1>case tag %i:@ %a@]" ordinal lam l
          | Switch_constructor
              (Block (Tagged {tag = {name}} | Untagged {tag = {name}})) ->
            fprintf ppf "@[<hv 1>case constructor %S:@ %a@]" name lam l
          | Switch_constructor (Constant _) -> assert false)
        sw.sw_blocks;
      match sw.sw_failaction with
      | None -> ()
      | Some (l, _) ->
        if !spc then fprintf ppf "@ " else spc := true;
        fprintf ppf "@[<hv 1>default:@ %a@]" lam l
    in
    fprintf ppf "@[<1>(%s %a@ @[<v 0>%a@])@]"
      (match sw.sw_failaction with
      | None -> "switch*"
      | _ -> "switch")
      lam larg switch sw
  | Lstringswitch (arg, cases, default, _) ->
    let switch ppf cases =
      let spc = ref false in
      List.iter
        (fun (s, l, _) ->
          if !spc then fprintf ppf "@ " else spc := true;
          fprintf ppf "@[<hv 1>case \"%s\":@ %a@]" (String.escaped s) lam l)
        cases;
      match default with
      | Some (default, _) ->
        if !spc then fprintf ppf "@ " else spc := true;
        fprintf ppf "@[<hv 1>default:@ %a@]" lam default
      | None -> ()
    in
    fprintf ppf "@[<1>(stringswitch %a@ @[<v 0>%a@])@]" lam arg switch cases
  | Lstaticraise (i, ls) ->
    let lams ppf largs = List.iter (fun l -> fprintf ppf "@ %a" lam l) largs in
    fprintf ppf "@[<2>(exit@ %d%a)@]" i lams ls
  | Lstaticcatch (lbody, (i, vars), lhandler, _) ->
    fprintf ppf "@[<2>(catch@ %a@;<1 -1>with (%d%a)@ %a)@]" lam lbody i
      (fun ppf vars ->
        match vars with
        | [] -> ()
        | _ -> List.iter (fun x -> fprintf ppf " %a" Ident.print x) vars)
      vars lam lhandler
  | Ltrywith (lbody, param, lhandler) ->
    fprintf ppf "@[<2>(try@ %a@;<1 -1>with %a@ %a)@]" lam lbody Ident.print
      param lam lhandler
  | Ltryfinally (lbody, lfinally) ->
    fprintf ppf "@[<2>(try@ %a@;<1 -1>finally@ %a)@]" lam lbody lam lfinally
  | Lifthenelse (lcond, lif, lelse, _) ->
    fprintf ppf "@[<2>(if@ %a@ %a@ %a)@]" lam lcond lam lif lam lelse
  | Lsequence (l1, l2) -> fprintf ppf "@[<2>(seq@ %a@ %a)@]" lam l1 sequence l2
  | Lbreak -> fprintf ppf "break"
  | Lcontinue -> fprintf ppf "continue"
  | Lwhile (lcond, lbody) ->
    fprintf ppf "@[<2>(while@ %a@ %a)@]" lam lcond lam lbody
  | Lfor (param, lo, hi, dir, body) ->
    fprintf ppf "@[<2>(for %a@ %a@ %s@ %a@ %a)@]" Ident.print param lam lo
      (match dir with
      | Upto -> "to"
      | Downto -> "downto")
      lam hi lam body
  | Lfor_of (param, iterable, body) ->
    fprintf ppf "@[<2>(for_of %a@ %a@ %a)@]" Ident.print param lam iterable lam
      body
  | Lfor_await_of (param, iterable, body) ->
    fprintf ppf "@[<2>(for_await_of %a@ %a@ %a)@]" Ident.print param lam
      iterable lam body
  | Lassign (id, expr) ->
    fprintf ppf "@[<2>(assign@ %a@ %a)@]" Ident.print id lam expr

and sequence ppf = function
  | Lsequence (l1, l2) -> fprintf ppf "%a@ %a" sequence l1 sequence l2
  | l -> lam ppf l

let lambda = lam

let serialize (filename : string) (l : Lambda.t) : unit =
  let ou = open_out filename in
  let old = Format.get_margin () in
  Format.set_margin 10000;
  let fmt = Format.formatter_of_out_channel ou in
  lambda fmt l;
  Format.pp_print_flush fmt ();
  close_out ou;
  Format.set_margin old

let lambda_to_string l = Format.asprintf "%a" lambda l
