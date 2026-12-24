(* The built-in JSX transform: rewrites the parsetree's JSX elements and
   components as calls to the configured JSX module (see README.md). Version 4,
   from [jsx_version] or a [@jsxConfig] attribute, is the only transform. *)

val rewrite_implementation :
  jsx_version:int ->
  jsx_module:string ->
  jsx_elements:string option ->
  Parsetree.structure ->
  Parsetree.structure

val rewrite_signature :
  jsx_version:int ->
  jsx_module:string ->
  jsx_elements:string option ->
  Parsetree.signature ->
  Parsetree.signature
