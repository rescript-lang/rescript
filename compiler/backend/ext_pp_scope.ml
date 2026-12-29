(* Copyright (C) 2015-2016 Bloomberg Finance L.P.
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

(* Stamps seen for one mangled name, each mapped to its printed name.
   [next] is the first suffix to try; every suffix below it is assigned or
   was already taken when skipped. *)
type stamps = {next: int; stamps: string Map_int.t}

(* [used] holds every printed name in scope. Identifiers may contain [$], so
   a suffixed name like [x$1] can equal another identifier's mangled name;
   new names are checked against [used] instead of being assumed fresh.
   [reserved] holds the raw JS names the program refers to or [%%raw]
   programs declare (see {!reserve}), which a suffixed name must not capture.
   [declared] holds the names that a [%%raw] program declares and the program
   reads as JS globals, which no toplevel binding may take. *)
type t = {
  names: stamps Map_string.t;
  used: Set_string.t;
  reserved: Set_string.t;
  declared: Set_string.t;
}

let empty : t =
  {
    names = Map_string.empty;
    used = Set_string.empty;
    reserved = Set_string.empty;
    declared = Set_string.empty;
  }

let reserve (cxt : t) ~(declared : Set_string.t) (reserved : Set_string.t) : t =
  {cxt with reserved; declared}

(* A binding the source names may take a reserved name unsuffixed:
   [Js_pass_external_shadow] rewrote any reference to that raw name in its
   scope to [globalThis.x]. A binding the compiler synthesizes
   ({!Ext_ident.is_synthesized}) avoids every reserved name instead, so that
   it shadows nothing. A name that a [%%raw] program declares is no property
   of [globalThis], so there the rewrite would be wrong: references to it stay
   unchanged, and a binding avoids it where they are in the binding's scope.
   In a function, the scope starts with the free variables of the function
   (see {!sub_scope}), which include every JS global read in it, so a binding
   there avoids exactly the globals read in the function. At the toplevel a
   binding avoids every name in [declared]. A JS global ([Ext_ident.is_js],
   added by {!merge}) is that raw name itself. *)
let add_ident ~js ~synthesized ~mangled:name (stamp : int) (cxt : t) :
    string * t =
  let {next; stamps} =
    match Map_string.find_opt name cxt.names with
    | None -> {next = 0; stamps = Map_int.empty}
    | Some s -> s
  in
  match Map_int.find_opt stamp stamps with
  | Some str -> (str, cxt)
  | None ->
    let rec pick i =
      let str = if i = 0 then name else Printf.sprintf "%s$%d" name i in
      if
        Set_string.mem str cxt.used
        || ((i > 0 || synthesized) && Set_string.mem str cxt.reserved)
        || ((not js) && Set_string.mem str cxt.declared)
      then pick (i + 1)
      else (i, str)
    in
    let i, str = pick next in
    ( str,
      {
        names =
          Map_string.add name
            {next = i + 1; stamps = Map_int.add stamp str stamps}
            cxt.names;
        used = Set_string.add str cxt.used;
        reserved = cxt.reserved;
        declared = cxt.declared;
      } )

(**
   same as {!ident} except it generates a string instead of doing the printing
   For fast/debug mode, we can generate the name as 
       [Printf.sprintf "%s$%d" name id.stamp] which is 
       not relevant to the context       

   Attention: 
   - $$Array.length, due to the fact that global module is 
       always printed in the begining(via imports), so you get a gurantee, 
       (global modules will not be printed as [List$1]) 

       However, this means we loose the ability of dynamic loading, is it a big 
       deal? we can fix this by a scanning first, since we already know which 
       modules are global
   - collision
      It is obvious that for the same identifier that they 
      print the same name.

      It also needs to be hold that for two different identifiers,  
      they print different names:
   - This happens when they escape to the same name and 
        share the  same stamp
      So the key has to be mangled name  + stamp
      otherwise, if two identifier happens to have same mangled name,
      if we use the original name as key, they can have same id (like 0).
      then it caused a collision

      Here we can guarantee that if mangled name and stamp are not all the same
      they can not have a collision

*)
let str_of_ident (cxt : t) (id : Ident.t) : string * t =
  if Ext_ident.is_js id then (* reserved by compiler *)
    (id.name, cxt)
  else
    let id_name = id.name in
    let name = Ext_ident.convert id_name in
    add_ident ~js:false
      ~synthesized:(Ext_ident.is_synthesized id)
      ~mangled:name id.stamp cxt

let ident (cxt : t) f (id : Ident.t) : t =
  let str, cxt = str_of_ident cxt id in
  Ext_pp.string f str;
  cxt

let merge (cxt : t) (set : Set_ident.t) =
  Set_ident.fold
    (fun ident acc ->
      snd
        (add_ident ~js:(Ext_ident.is_js ident)
           ~synthesized:(Ext_ident.is_synthesized ident)
           ~mangled:(Ext_ident.convert ident.name)
           ident.stamp acc))
    set cxt

(* Assume that all idents are already in [scope]
   so both [param/0] and [param/1] are in idents, we don't need
   update twice,  once is enough
*)
let sub_scope (scope : t) (idents : Set_ident.t) : t =
  Set_ident.fold
    (fun {name} acc ->
      let mangled = Ext_ident.convert name in
      match Map_string.find mangled scope.names with
      | exception Not_found -> assert false
      | stamps ->
        if Map_string.mem mangled acc.names then acc
        else
          {
            acc with
            names = Map_string.add mangled stamps acc.names;
            used =
              Map_int.fold
                (fun _ str used -> Set_string.add str used)
                stamps.stamps acc.used;
          })
    idents
    (* Without [declared]: the JS globals among [idents] keep a binding in the
       function off the names that it has to avoid (see {!add_ident}) *)
    {empty with reserved = scope.reserved}
