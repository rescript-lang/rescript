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

(* Inclusion checks for the core language *)

open Asttypes
open Path
open Types
open Typedtree

(* Inclusion between value descriptions *)

exception Dont_match

(* When comparing externals in signatures, re-derive arity/from_constructor from
   the value's type so abstract aliases (e.g. opaque function types) don't keep
   default zeros stored in the primitive descriptor, which would make equal
   externals look different. *)
let normalize_primitive ~env val_type (prim : Primitive.description) =
  match Ctype.get_arity env val_type with
  | Some prim_arity ->
    let prim_from_constructor =
      match (Ctype.repr val_type).desc with
      | Tconstr _ -> true
      | _ -> prim.prim_from_constructor
    in
    Primitive.with_arity prim ~arity:prim_arity
      ~from_constructor:prim_from_constructor
  | None -> prim

let value_descriptions ~loc env name (vd1 : Types.value_description)
    (vd2 : Types.value_description) =
  Builtin_attributes.check_deprecated_inclusion ~def:vd1.val_loc
    ~use:vd2.val_loc loc vd1.val_attributes vd2.val_attributes (Ident.name name);
  if Ctype.moregeneral env true vd1.val_type vd2.val_type then
    match (vd1.val_kind, vd2.val_kind) with
    | Val_prim p1, Val_prim p2 ->
      let p1 = normalize_primitive ~env vd1.val_type p1 in
      let p2 = normalize_primitive ~env vd2.val_type p2 in
      if Primitive.coercible p1 p2 then Tcoerce_none else raise Dont_match
    | Val_prim {prim_kind = Kind_inline_const _}, Val_reg ->
      (* The constant is also a field of the implementation *)
      Tcoerce_none
    | Val_prim p, Val_reg ->
      let pc =
        {
          pc_desc = p;
          pc_type = vd2.Types.val_type;
          pc_env = env;
          pc_loc = vd1.Types.val_loc;
          pc_id = name;
        }
      in
      Tcoerce_primitive pc
    | Val_reg, Val_prim _ -> raise Dont_match
    | Val_reg, Val_reg -> Tcoerce_none
  else raise Dont_match

(* Inclusion between "private" annotations *)

let private_flags decl1 decl2 =
  match (decl1.type_private, decl2.type_private) with
  | Private, Public ->
    decl2.type_kind = Type_abstract
    && (decl2.type_manifest = None || decl1.type_kind <> Type_abstract)
  | _, _ -> true

(* Inclusion between manifest types (particularly for private row types) *)

let is_absrow env ty =
  match ty.desc with
  | Tconstr (Pident _, _, _) -> (
    match Ctype.expand_head env ty with
    | {desc = Tobject _ | Tvariant _} -> true
    | _ -> false)
  | _ -> false

let type_manifest env ty1 params1 ty2 params2 priv2 =
  let ty1' = Ctype.expand_head env ty1 and ty2' = Ctype.expand_head env ty2 in
  match (ty1'.desc, ty2'.desc) with
  | Tvariant row1, Tvariant row2 when is_absrow env (Btype.row_more row2) ->
    let row1 = Btype.row_repr row1 and row2 = Btype.row_repr row2 in
    Ctype.equal env true (ty1 :: params1) (row2.row_more :: params2)
    && (match row1.row_more with
      | {desc = Tvar _ | Tconstr _ | Tnil} -> true
      | _ -> false)
    &&
    let r1, r2, pairs =
      Ctype.merge_row_fields row1.row_fields row2.row_fields
    in
    ((not row2.row_closed)
    || (row1.row_closed && Ctype.filter_row_fields false r1 = []))
    && List.for_all
         (fun (_, f) ->
           match Btype.row_field_repr f with
           | Rabsent | Reither _ -> true
           | Rpresent _ -> false)
         r2
    &&
    let to_equal = ref (List.combine params1 params2) in
    List.for_all
      (fun (_, f1, f2) ->
        match (Btype.row_field_repr f1, Btype.row_field_repr f2) with
        | Rpresent (Some t1), (Rpresent (Some t2) | Reither (false, [t2], _, _))
          ->
          to_equal := (t1, t2) :: !to_equal;
          true
        | Rpresent None, (Rpresent None | Reither (true, [], _, _)) -> true
        | Reither (c1, tl1, _, _), Reither (c2, tl2, _, _)
          when List.length tl1 = List.length tl2 && c1 = c2 ->
          to_equal := List.combine tl1 tl2 @ !to_equal;
          true
        | Rabsent, (Reither _ | Rabsent) -> true
        | _ -> false)
      pairs
    &&
    let tl1, tl2 = List.split !to_equal in
    Ctype.equal env true tl1 tl2
  | Tobject fi1, Tobject fi2 when is_absrow env (snd (Ctype.flatten_fields fi2))
    ->
    let fields2, rest2 = Ctype.flatten_fields fi2 in
    Ctype.equal env true (ty1 :: params1) (rest2 :: params2)
    &&
    let fields1, rest1 = Ctype.flatten_fields fi1 in
    (match rest1 with
      | {desc = Tnil | Tvar _ | Tconstr _} -> true
      | _ -> false)
    &&
    let pairs, _miss1, miss2 = Ctype.associate_fields fields1 fields2 in
    miss2 = []
    (* The signature must not grant write capability the implementation
          lacks; an implementation's settable field may be abstracted to a
          read-only one. *)
    && List.for_all
         (fun ((f1 : Ctype.field_info), (f2 : Ctype.field_info)) ->
           match Btype.mutability_repr f2.f_mut with
           | Mutable -> Btype.mutability_repr f1.f_mut = Asttypes.Mutable
           | Immutable -> true)
         pairs
    &&
    let tl1, tl2 =
      List.split
        (List.map (fun (f1, f2) -> (f1.Ctype.f_typ, f2.Ctype.f_typ)) pairs)
    in
    Ctype.equal env true (params1 @ tl1) (params2 @ tl2)
  | _ ->
    let rec check_super ty1 =
      Ctype.equal env true (ty1 :: params1) (ty2 :: params2)
      || priv2 = Private
         &&
           try
             check_super
               (Ctype.try_expand_once_opt env (Ctype.expand_head env ty1))
           with Ctype.Cannot_expand -> false
    in
    check_super ty1

(* Inclusion between type declarations *)

type type_mismatch =
  | Arity
  | Privacy
  | Kind
  | Constraint
  | Manifest
  | Variance
  | Field_type of Ident.t
  | Field_mutable of Ident.t
  | Field_optional of Ident.t
  | Field_renamed of string * string
  | Field_runtime_name of Ident.t * string * string
  | Field_missing of bool * Ident.t
  | Field_order of string list
  | Constructor_type of Ident.t
  | Constructor_arity of Ident.t
  | Constructor_renamed of string * string
  | Constructor_missing of bool * Ident.t
  | Constructor_order of string list
  | Constructor_record of Ident.t * type_mismatch list
  | Record_representation of record_representation * record_representation
  | Unboxed_representation of bool (* true means second one is unboxed *)
  | Immediate
  | Tag_name
  | Variant_representation of Ident.t
  | Runtime_annotation of string * string
  | Not_undefined

(* A side of a comparison as a label: "the actual" and "declaration" make
   "Actual declaration" *)
let label side decl =
  let side =
    match String.split_on_char ' ' side with
    | "the" :: rest -> String.concat " " rest
    | _ -> side
  in
  String.capitalize_ascii (side ^ " " ^ decl)

(* [lead_in] introduces the two lines of a difference in runtime
   representation; without it they stand under a lead-in printed before *)
let rec report_type_mismatch0 ?(lead_in = true) first second decl ppf err =
  let pr fmt = Format.fprintf ppf fmt in
  match err with
  | Arity -> pr "They have different arities"
  | Privacy -> pr "A private type would be revealed"
  | Kind -> pr "Their kinds differ"
  | Constraint -> pr "Their constraints differ"
  | Manifest -> ()
  | Variance -> pr "Their variances do not agree"
  | Field_type s -> pr "The types for field %s are not equal" (Ident.name s)
  | Field_mutable s ->
    pr "The mutability of field %s is different" (Ident.name s)
  | Field_optional s ->
    pr "The optional attribute of field %s is different" (Ident.name s)
  | Field_renamed (name1, name2) ->
    pr "The field %s is named %s in %s %s" name1 name2 second decl
  | Field_runtime_name (s, name1, name2) ->
    pr "The field %s has the runtime name %S in %s %s,@ but %S in %s %s"
      (Ident.name s) name1 first decl name2 second decl
  | Field_missing (b, s) ->
    pr "The field %s is only present in %s %s" (Ident.name s)
      (if b then second else first)
      decl
  | Field_order names ->
    pr "The fields are in another order in %s %s:@ %s" second decl
      (String.concat ", " names)
  | Constructor_type s ->
    pr "The types for constructor %s are not equal" (Ident.name s)
  | Constructor_arity s ->
    pr "The arities for constructor %s differ" (Ident.name s)
  | Constructor_renamed (name1, name2) ->
    pr "The constructor %s is named %s in %s %s" name1 name2 second decl
  | Constructor_missing (b, s) ->
    pr "The constructor %s is only present in %s %s" (Ident.name s)
      (if b then second else first)
      decl
  | Constructor_order names ->
    pr "The constructors are in another order in %s %s:@ %s" second decl
      (String.concat ", " names)
  | Constructor_record (s, errs) ->
    pr "@[<v 2>The records of constructor %s differ:%a@]" (Ident.name s)
      (report_type_mismatch first second decl)
      errs
  | Record_representation (_rep1, _rep2) ->
    pr "Their internal representations differ"
  | Unboxed_representation b ->
    pr "@[<v 2>Their internal representations differ:@,%s %s %s@]"
      (String.capitalize_ascii (if b then second else first))
      decl "uses unboxed representation"
  | Immediate -> pr "%s %s is not an immediate type" first decl
  | Tag_name -> pr "Their @tag annotations differ"
  | Variant_representation s ->
    pr "The internal representations for case %s are not equal" (Ident.name s)
  | Not_undefined ->
    if lead_in then pr "@[<v 2>Their runtime representations differ:@,";
    pr "%s: can hold undefined@,%s: @notUndefined" (label first decl)
      (label second decl);
    if lead_in then pr "@]"
  | Runtime_annotation (declared1, declared2) ->
    if lead_in then pr "@[<v 2>Their runtime representations differ:@,";
    pr "%s: %s@,%s: %s" (label first decl) declared1 (label second decl)
      declared2;
    if lead_in then pr "@]"

(* Each reason on a line after a break. [read_the_same] puts them under a note
   that the declarations print the same, which then replaces the lead-in of a
   difference in runtime representation. *)
and report_type_mismatch ?(read_the_same = false) first second decl ppf errs =
  let report ppf =
    List.iter (fun err ->
        match err with
        | Manifest -> ()
        (* Its lines are labels, or its errors sentences of their own *)
        | Runtime_annotation _ | Not_undefined ->
          Format.fprintf ppf "@ %a"
            (report_type_mismatch0 ~lead_in:(not read_the_same) first second
               decl)
            err
        | Constructor_record _ ->
          Format.fprintf ppf "@ %a"
            (report_type_mismatch0 first second decl)
            err
        | _ ->
          Format.fprintf ppf "@ %a."
            (report_type_mismatch0 first second decl)
            err)
  in
  if read_the_same then
    Format.fprintf ppf
      "@ @[<v 2>The declarations read the same, but a type they mention \
       differs:%a@]"
      report errs
  else report ppf errs

(* The entries of two declarations of a record or a variant, lined up by
   name: those of the second declaration in its order, then those that only
   the first one has. *)
type 'a aligned =
  | Both of 'a * int * 'a * int
  | Renamed of 'a * 'a
  | Only_first of 'a
  | Only_second of 'a

(* The aligned entries, and the names in both declarations in the order of
   the second one when the first one has them in another order.

   The entries that the other declaration lacks fall into gaps, each after an
   entry both have, or at the start. When a gap holds as many of them in each
   declaration, they are renamings, paired in order. *)
let align_by_name name l1 l2 =
  let positions l =
    let tbl = Hashtbl.create 7 in
    List.iteri (fun i x -> Hashtbl.replace tbl (name x) i) l;
    tbl
  in
  let pos1 = positions l1 and pos2 = positions l2 in
  let gaps l other =
    let tbl = Hashtbl.create 7 and gap = ref None in
    List.iter
      (fun x ->
        if Hashtbl.mem other (name x) then gap := Some (name x)
        else
          Hashtbl.replace tbl !gap
            (x :: Option.value ~default:[] (Hashtbl.find_opt tbl !gap)))
      l;
    tbl
  in
  let gaps1 = gaps l1 pos2 in
  let renamings = Hashtbl.create 7 and renamed = Hashtbl.create 7 in
  Hashtbl.iter
    (fun gap xs2 ->
      match Hashtbl.find_opt gaps1 gap with
      | Some xs1 when List.length xs1 = List.length xs2 ->
        List.iter2
          (fun x1 x2 ->
            Hashtbl.replace renamings (name x2) x1;
            Hashtbl.replace renamed (name x1) ())
          xs1 xs2
      | Some _ | None -> ())
    (gaps l2 pos1);
  let a1 = Array.of_list l1 in
  let in_second =
    List.mapi
      (fun i x2 ->
        match Hashtbl.find_opt pos1 (name x2) with
        | Some i1 -> Both (a1.(i1), i1, x2, i)
        | None -> (
          match Hashtbl.find_opt renamings (name x2) with
          | Some x1 -> Renamed (x1, x2)
          | None -> Only_second x2))
      l2
  in
  let only_first =
    List.filter_map
      (fun x1 ->
        if Hashtbl.mem pos2 (name x1) || Hashtbl.mem renamed (name x1) then None
        else Some (Only_first x1))
      l1
  in
  let common l other =
    List.filter_map
      (fun x -> if Hashtbl.mem other (name x) then Some (name x) else None)
      l
  in
  let order2 = common l2 pos1 in
  (in_second @ only_first, if common l1 pos2 = order2 then None else Some order2)

(* Declarations that agree on their names, as most do, need no tables *)
let align name l1 l2 =
  if
    List.compare_lengths l1 l2 = 0
    && List.for_all2 (fun x1 x2 -> String.equal (name x1) (name x2)) l1 l2
  then
    ( List.mapi (fun i (x1, x2) -> Both (x1, i, x2, i)) (List.combine l1 l2),
      None )
  else align_by_name name l1 l2

let rec compare_constructor_arguments env cstr params1 params2 arg1 arg2 =
  match (arg1, arg2) with
  | Types.Cstr_tuple arg1, Types.Cstr_tuple arg2 ->
    if List.length arg1 <> List.length arg2 then [Constructor_arity cstr]
    else if
      (* Ctype.equal must be called on all arguments at once, cf. PR#7378 *)
      Ctype.equal env true (params1 @ arg1) (params2 @ arg2)
    then []
    else [Constructor_type cstr]
  | Types.Cstr_record l1, Types.Cstr_record l2 -> (
    match compare_records env params1 params2 l1 l2 with
    | [] -> []
    | errs -> [Constructor_record (cstr, errs)])
  | _ -> [Constructor_type cstr]

and compare_variants ~loc env params1 params2 ~layout1 ~layout2
    (cstrs1 : Types.constructor_declaration list)
    (cstrs2 : Types.constructor_declaration list) =
  let name (cd : Types.constructor_declaration) = Ident.name cd.cd_id in
  let aligned, order = align name cstrs1 cstrs2 in
  List.concat_map
    (function
      | Both (cd1, i1, cd2, i2) ->
        compare_constructors ~loc env params1 params2 ~layout1 ~layout2 cd1 i1
          cd2 i2
      | Renamed (cd1, cd2) -> [Constructor_renamed (name cd1, name cd2)]
      | Only_first cd1 -> [Constructor_missing (false, cd1.cd_id)]
      | Only_second cd2 -> [Constructor_missing (true, cd2.cd_id)])
    aligned
  @
  match order with
  | None -> []
  | Some names -> [Constructor_order names]

(* [i1] and [i2] are the positions of the constructors in their layouts *)
and compare_constructors ~loc env params1 params2 ~layout1 ~layout2
    (cd1 : Types.constructor_declaration) i1
    (cd2 : Types.constructor_declaration) i2 =
  Builtin_attributes.check_deprecated_inclusion ~def:cd1.cd_loc ~use:cd2.cd_loc
    loc cd1.cd_attributes cd2.cd_attributes (Ident.name cd1.cd_id);
  let r =
    match (cd1.cd_res, cd2.cd_res) with
    | Some r1, Some r2 ->
      if Ctype.equal env true [r1] [r2] then
        compare_constructor_arguments env cd1.cd_id [r1] [r2] cd1.cd_args
          cd2.cd_args
      else [Constructor_type cd1.cd_id]
    | Some _, None | None, Some _ -> [Constructor_type cd1.cd_id]
    | _ ->
      compare_constructor_arguments env cd1.cd_id params1 params2 cd1.cd_args
        cd2.cd_args
  in
  if r <> [] then r
  else
    match Runtime_attributes.is_nullary_variant cd1.cd_args with
    | true ->
      let tag_type1 = Variant_runtime.constructor_tag layout1 i1 in
      let tag_type2 = Variant_runtime.constructor_tag layout2 i2 in
      if tag_type1 <> tag_type2 then [Variant_representation cd1.cd_id] else []
    | false -> (
      (* A tagged case with a payload carries its tag in the object; an
         untagged one is its payload, whatever its [@as], and is compared by
         its payload kind *)
      match
        ( Variant_runtime.constructor_at layout1 i1,
          Variant_runtime.constructor_at layout2 i2 )
      with
      | Block (Tagged {tag = tag1}), Block (Tagged {tag = tag2})
        when tag1.literal <> tag2.literal ->
        [Variant_representation cd1.cd_id]
      (* An unknown payload in the second declaration is the only payload case
         and has no check, so any first one agrees *)
      | ( Block (Untagged {block_type = block_type1}),
          Block (Untagged {block_type = block_type2}) )
        when block_type1 <> block_type2 && block_type2 <> UnknownType ->
        [Variant_representation cd1.cd_id]
      | _ -> [])

and compare_records env params1 params2 (labels1 : Types.label_declaration list)
    (labels2 : Types.label_declaration list) =
  let name (ld : Types.label_declaration) = Ident.name ld.ld_id in
  let aligned, order = align name labels1 labels2 in
  let pairs =
    List.filter_map
      (function
        | Both (ld1, _, ld2, _) -> Some (ld1, ld2)
        | Renamed _ | Only_first _ | Only_second _ -> None)
      aligned
  in
  (* The fields whose types differ. All the types are compared at once first;
     when that fails, each field with the fields before it that agree, as
     they are added to the parameters, cf. PR#7378 *)
  let type_mismatches =
    let types1 = List.map (fun (ld1, _) -> ld1.Types.ld_type) pairs in
    let types2 = List.map (fun (_, ld2) -> ld2.Types.ld_type) pairs in
    if Ctype.equal env true (params1 @ types1) (params2 @ types2) then []
    else
      let _, _, mismatches =
        List.fold_left
          (fun (params1, params2, mismatches) (ld1, ld2) ->
            let params1' = ld1.Types.ld_type :: params1 in
            let params2' = ld2.Types.ld_type :: params2 in
            if Ctype.equal env true params1' params2' then
              (params1', params2', mismatches)
            else (params1, params2, ld1.ld_id :: mismatches))
          (params1, params2, []) pairs
      in
      mismatches
  in
  let compare_fields (ld1 : Types.label_declaration) ld2 =
    let name1 = Record_runtime.declaration_name ld1 in
    let name2 = Record_runtime.declaration_name ld2 in
    List.concat
      [
        (if ld1.ld_mutable <> ld2.ld_mutable then [Field_mutable ld1.ld_id]
         else []);
        (if ld1.ld_optional <> ld2.ld_optional then [Field_optional ld1.ld_id]
         else []);
        (if name1 <> name2 then [Field_runtime_name (ld1.ld_id, name1, name2)]
         else []);
        (* The type of an optional field is an option, which [Field_optional]
           already reports *)
        (if
           ld1.ld_optional = ld2.ld_optional
           && List.exists (Ident.same ld1.ld_id) type_mismatches
         then [Field_type ld1.ld_id]
         else []);
      ]
  in
  List.concat_map
    (function
      | Both (ld1, _, ld2, _) -> compare_fields ld1 ld2
      | Renamed (ld1, ld2) -> [Field_renamed (name ld1, name ld2)]
      | Only_first ld1 -> [Field_missing (false, ld1.ld_id)]
      | Only_second ld2 -> [Field_missing (true, ld2.ld_id)])
    aligned
  @
  match order with
  | None -> []
  | Some names -> [Field_order names]

(* What the second declaration states about its values at run time must
   hold for the first. Values are recognized by the class or [typeof] the
   second states, so the first must state the same; stating nothing hides it.
   [@notUndefined] lets clients unbox [option] of the type, so the first must
   be a type that cannot hold [undefined] either, or one whose representation
   the compiler does not see, which has none that contradicts it. *)
let compare_runtime_annotations env id decl1 decl2 =
  (* The second declaration's shape was resolved in its own environment, so
     it is what users of the second declaration see *)
  match decl2.type_shape with
  | Unstated -> []
  | Never_undefined -> (
    let env = Env.add_type ~check:false id decl1 env in
    let ty =
      Btype.newgenty (Tconstr (Pident id, decl1.type_params, ref Mnil))
    in
    match Typeopt.undefinedness env ty with
    | Cannot_be_undefined | Unseen -> []
    | Stands_for_another | Can_be_undefined -> [Not_undefined])
  | Recognized_as block_type2 ->
    let declared2 = Some block_type2 in
    (* What the first declaration states, or what its structure gives *)
    let declared1 =
      let env = Env.add_type ~check:false id decl1 env in
      Variant_layout.payload_kind ~env
        (Btype.newgenty (Tconstr (Pident id, decl1.type_params, ref Mnil)))
    in
    if declared1 = declared2 then []
    else
      [
        Runtime_annotation
          ( Runtime_attributes.describe_declared_values declared1,
            Runtime_attributes.describe_declared_values declared2 );
      ]

let type_declarations ?(equality = false) ~loc env name decl1 id decl2 =
  Builtin_attributes.check_deprecated_inclusion ~def:decl1.type_loc
    ~use:decl2.type_loc loc decl1.type_attributes decl2.type_attributes name;
  if decl1.type_arity <> decl2.type_arity then [Arity]
  else if not (private_flags decl1 decl2) then [Privacy]
  else
    let err =
      match (decl1.type_manifest, decl2.type_manifest) with
      | _, None ->
        if Ctype.equal env true decl1.type_params decl2.type_params then []
        else [Constraint]
      | Some ty1, Some ty2 ->
        if
          type_manifest env ty1 decl1.type_params ty2 decl2.type_params
            decl2.type_private
        then []
        else [Manifest]
      | None, Some ty2 ->
        let ty1 =
          Btype.newgenty (Tconstr (Pident id, decl2.type_params, ref Mnil))
        in
        if Ctype.equal env true decl1.type_params decl2.type_params then
          if Ctype.equal env false [ty1] [ty2] then [] else [Manifest]
        else [Constraint]
    in
    let err =
      if err <> [] then err else compare_runtime_annotations env id decl1 decl2
    in
    if err <> [] then err
    else
      let err =
        let is_unboxed decl =
          match decl.type_kind with
          | Type_variant (_, layout_ref) ->
            let layout = Variant_runtime.get_layout layout_ref in
            let {Variant_runtime.unboxed} =
              Variant_coercion.runtime_configuration
                ~type_representation:decl.type_representation ~layout
            in
            unboxed
          | Type_abstract | Type_record _ | Type_open ->
            decl.type_representation = Unboxed
        in
        match (decl2.type_kind, is_unboxed decl1, is_unboxed decl2) with
        | Type_abstract, _, _ -> []
        | _, true, false -> [Unboxed_representation false]
        | _, false, true -> [Unboxed_representation true]
        | _ -> []
      in
      if err <> [] then err
      else
        let err =
          let tag_name decl =
            match decl.type_kind with
            | Type_variant (_, layout_ref) ->
              let layout = Variant_runtime.get_layout layout_ref in
              let configuration : Variant_runtime.configuration =
                Variant_coercion.runtime_configuration
                  ~type_representation:decl.type_representation ~layout
              in
              configuration.tag_name
            | Type_abstract | Type_record _ | Type_open -> None
          in
          let tag1 = tag_name decl1 in
          let tag2 = tag_name decl2 in
          if tag1 <> tag2 then [Tag_name] else err
        in
        if err <> [] then err
        else
          let err =
            match (decl1.type_kind, decl2.type_kind) with
            | _, Type_abstract -> []
            | ( Type_variant (cstrs1, layout_ref1),
                Type_variant (cstrs2, layout_ref2) ) ->
              let mark cstrs usage name decl =
                List.iter
                  (fun c ->
                    Env.mark_constructor_used usage env name decl
                      (Ident.name c.Types.cd_id))
                  cstrs
              in
              let usage =
                if decl1.type_private = Private || decl2.type_private = Public
                then Env.Positive
                else Env.Privatize
              in
              mark cstrs1 usage name decl1;
              if equality then mark cstrs2 Env.Positive (Ident.name id) decl2;
              compare_variants ~loc env decl1.type_params decl2.type_params
                ~layout1:(Variant_runtime.get_layout layout_ref1)
                ~layout2:(Variant_runtime.get_layout layout_ref2)
                cstrs1 cstrs2
            | Type_record (labels1, rep1), Type_record (labels2, rep2) ->
              let err =
                compare_records env decl1.type_params decl2.type_params labels1
                  labels2
              in
              if err <> [] || rep1 = rep2 then err
              else [Record_representation (rep1, rep2)]
            | Type_open, Type_open -> []
            | _, _ -> [Kind]
          in
          if err <> [] then err
          else
            let abstr =
              decl2.type_kind = Type_abstract && decl2.type_manifest = None
            in
            (* If attempt to assign a non-immediate type (e.g. string) to a type that
             * must be immediate, then we error *)
            let err =
              if abstr && (not decl1.type_immediate) && decl2.type_immediate
              then [Immediate]
              else []
            in
            if err <> [] then err
            else
              let need_variance =
                abstr
                || decl1.type_private = Private
                || decl1.type_kind = Type_open
              in
              if not need_variance then []
              else
                let abstr = abstr || decl2.type_private = Private in
                let opn =
                  decl2.type_kind = Type_open && decl2.type_manifest = None
                in
                let constrained ty = not Btype.(is_Tvar (repr ty)) in
                if
                  List.for_all2
                    (fun ty (v1, v2) ->
                      let open Variance in
                      let imp a b = (not a) || b in
                      let co1, cn1 = get_upper v1 and co2, cn2 = get_upper v2 in
                      (if abstr then imp co1 co2 && imp cn1 cn2
                       else if opn || constrained ty then co1 = co2 && cn1 = cn2
                       else true)
                      &&
                      let p1, n1, i1, j1 = get_lower v1
                      and p2, n2, i2, j2 = get_lower v2 in
                      imp abstr
                        (imp p2 p1 && imp n2 n1 && imp i2 i1 && imp j2 j1))
                    decl2.type_params
                    (List.combine decl1.type_variance decl2.type_variance)
                then []
                else [Variance]

(* Inclusion between extension constructors *)

let extension_constructors env id ext1 ext2 =
  let usage =
    if ext1.ext_private = Private || ext2.ext_private = Public then Env.Positive
    else Env.Privatize
  in
  Env.mark_extension_used usage env ext1 (Ident.name id);
  let ty1 =
    Btype.newgenty
      (Tconstr (ext1.ext_type_path, ext1.ext_type_params, ref Mnil))
  in
  let ty2 =
    Btype.newgenty
      (Tconstr (ext2.ext_type_path, ext2.ext_type_params, ref Mnil))
  in
  if
    Ctype.equal env true
      (ty1 :: ext1.ext_type_params)
      (ty2 :: ext2.ext_type_params)
  then
    if
      compare_constructor_arguments env (Ident.create "") ext1.ext_type_params
        ext2.ext_type_params ext1.ext_args ext2.ext_args
      = []
    then
      if
        match (ext1.ext_ret_type, ext2.ext_ret_type) with
        | Some r1, Some r2 when not (Ctype.equal env true [r1] [r2]) -> false
        | Some _, None | None, Some _ -> false
        | _ -> true
      then
        match (ext1.ext_private, ext2.ext_private) with
        | Private, Public -> false
        | _, _ -> true
      else false
    else false
  else false
