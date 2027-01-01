open Config_types

exception Error = Config_types.Error

let fail path message = raise (Error (Printf.sprintf "%s: %s" path message))

let fail_read path message =
  raise (Error (Printf.sprintf "Could not read '%s': %s" path message))

let member name fields = List.assoc_opt name fields

let optional_member name fields =
  match member name fields with
  | None | Some `Null -> None
  | value -> value

type field_policy = {known: string list; duplicate_checked: string list}

let reject_all_duplicates known = {known; duplicate_checked = known}

(* Fields that take effect, unlike unsupported and no-op legacy fields, which
   are accepted but ignored. *)
let supported_fields policy = policy.duplicate_checked

(* Deprecated field names and the fields that replace them. *)
let deprecated_field_aliases =
  [
    ("bs-dependencies", "dependencies");
    ("bs-dev-dependencies", "dev-dependencies");
    ("bsc-flags", "compiler-flags");
  ]

let unsupported_configuration_fields =
  [
    "ignored-dirs";
    "generators";
    "cut-generators";
    "pp-flags";
    "entries";
    "bs-external-includes";
  ]

let configuration_duplicate_fields =
  [
    "name";
    "sources";
    "package-specs";
    "warnings";
    "suffix";
    "dependencies";
    "bs-dependencies";
    "dev-dependencies";
    "bs-dev-dependencies";
    "features";
    "module-variants";
    "ppx-flags";
    "compiler-flags";
    "bsc-flags";
    "namespace";
    "jsx";
    "sourceMap";
    "experimental-features";
    "gentypeconfig";
    "js-post-build";
    "editor";
    "reanalyze";
    "namespace-entry";
    "allowed-dependents";
  ]

let configuration_fields =
  {
    known = configuration_duplicate_fields @ unsupported_configuration_fields;
    duplicate_checked = configuration_duplicate_fields;
  }

let warning_fields = reject_all_duplicates ["number"; "error"]

(* jsx.mode and jsx.v3-dependencies no longer have any effect: they are
   accepted with any value and not reported as unknown. *)
let jsx_fields =
  {
    known =
      ["version"; "module"; "elements"; "preserve"; "mode"; "v3-dependencies"];
    duplicate_checked = ["version"; "module"; "elements"; "preserve"];
  }

let gentype_fields =
  reject_all_duplicates
    [
      "module";
      "moduleResolution";
      "exportInterfaces";
      "generatedFileExtension";
      "shims";
      "debug";
    ]

let js_post_build_fields = reject_all_duplicates ["cmd"]
let dependency_fields = reject_all_duplicates ["name"; "features"]

let source_fields = reject_all_duplicates ["dir"; "subdirs"; "type"; "feature"]

let package_spec_fields =
  reject_all_duplicates ["module"; "in-source"; "suffix"]

(* Fails on the second occurrence of a field accepted by [checked]. *)
let reject_repeated ~checked path context fields =
  let seen = Hashtbl.create (List.length fields) in
  List.iter
    (fun (name, _) ->
      if checked name then
        if Hashtbl.mem seen name then
          fail path (Printf.sprintf "duplicate field %S in %s" name context)
        else Hashtbl.add seen name ())
    fields

let reject_duplicate_fields path context policy fields =
  reject_repeated
    ~checked:(fun name -> List.mem name policy.duplicate_checked)
    path context fields

let reject_duplicates path context fields =
  reject_repeated ~checked:(fun _ -> true) path context fields

let string path field = function
  | `String value -> value
  | _ -> fail path (Printf.sprintf "field %S must be a string" field)

let bool path field = function
  | `Bool value -> value
  | _ -> fail path (Printf.sprintf "field %S must be a boolean" field)

let strings path field = function
  | `List values -> List.map (string path field) values
  | _ -> fail path (Printf.sprintf "field %S must be an array of strings" field)

let decode_module_variants path fields =
  match member "module-variants" fields with
  | None -> []
  | Some value ->
    let labels = strings path "module-variants" value in
    let seen = Hashtbl.create (List.length labels) in
    List.iter
      (fun label ->
        if
          label = ""
          || (not
                (match label.[0] with
                | 'a' .. 'z' -> true
                | _ -> false))
          || not
               (String.for_all
                  (function
                    | 'a' .. 'z' | '0' .. '9' | '_' | '-' -> true
                    | _ -> false)
                  label)
        then
          fail path
            (Printf.sprintf
               "Invalid module-variants label %S: labels must match \
                ^[a-z][a-z0-9_-]*$"
               label);
        if label = "default" then
          fail path
            "The module-variants label \"default\" is reserved for the \
             unsuffixed implementation";
        if Hashtbl.mem seen label then
          fail path (Printf.sprintf "Duplicate module-variants label %S" label);
        Hashtbl.add seen label ())
      labels;
    (* Declaration order has no semantic meaning. *)
    List.sort String.compare labels

(* A string namespace combined with a namespace-entry is converted with the
   Pascal case of the convert_case Rust crate (0.6) that the original build
   system used, which rescript.json files already depend on: "my_lib" names
   the namespace MyLib. Words split at '-', '_' and ' ' (which are dropped),
   between a lower-case letter and an upper-case letter or digit, between an
   upper-case letter and a digit,
   between a digit and a letter, and before the last capital of an acronym
   followed by a lower-case letter ("ABCdef" -> "AB", "Cdef"). Each word is
   then capitalized and the rest lower-cased. Characters that are neither
   letters nor digits, such as '.', stay inside their word. *)
let pascal_case_words value =
  let is_upper = function
    | 'A' .. 'Z' -> true
    | _ -> false
  in
  let is_lower = function
    | 'a' .. 'z' -> true
    | _ -> false
  in
  let is_digit = function
    | '0' .. '9' -> true
    | _ -> false
  in
  let length = String.length value in
  let words = ref [] in
  let word = Buffer.create length in
  let finish_word () =
    if Buffer.length word > 0 then (
      words := Buffer.contents word :: !words;
      Buffer.clear word)
  in
  String.iteri
    (fun index character ->
      match character with
      | '-' | '_' | ' ' -> finish_word ()
      | _ ->
        let splits_before =
          index > 0
          &&
          let previous = value.[index - 1] in
          (is_lower previous && (is_upper character || is_digit character))
          || (is_upper previous && is_digit character)
          || (is_digit previous && (is_upper character || is_lower character))
          || index + 1 < length
             && is_upper previous && is_upper character
             && is_lower value.[index + 1]
        in
        if splits_before then finish_word ();
        Buffer.add_char word character)
    value;
  finish_word ();
  List.rev !words

let pascal_case value =
  pascal_case_words value
  |> List.map (fun word ->
      String.capitalize_ascii (String.lowercase_ascii word))
  |> String.concat ""

(* convert_case's upper-flat case: a value that is already all capitals without
   word separators is used as the namespace unchanged. *)
let is_upper_flat_case value =
  String.concat "" (List.map String.uppercase_ascii (pascal_case_words value))
  = value

(* A module name as the ReScript scanner reads an upper-case identifier
   (syntax/parser/res_scanner.ml): an ASCII capital, then letters,
   digits, '_', '\'' and '$'. *)
let is_module_name value =
  value <> ""
  && (match value.[0] with
    | 'A' .. 'Z' -> true
    | _ -> false)
  && String.for_all
       (function
         | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '\'' | '$' -> true
         | _ -> false)
       value

(* The path of a module, such as MyLib.Jsx. Its first name is that of a file,
   which can be any file name: the compiler capitalizes it, so "react" and
   "my-jsx" are modules too. [Js_config.is_module_path] in the compiler checks
   the values of [@@jsxConfig] in the same way. *)
let module_path path field value =
  let value = string path field value in
  match String.split_on_char '.' value with
  | file_module :: submodules
    when file_module <> ""
         && (not (String.contains file_module '/'))
         && List.for_all is_module_name submodules ->
    value
  | _ ->
    fail path
      (Printf.sprintf
         "field \"%s\" must be a module or the path of one, such as \"MyLib\" \
          or \"MyLib.Jsx\", but it is \"%s\""
         field value)

let compiler_flags path field = function
  | `List values ->
    values
    |> List.concat_map (function
      | `String value ->
        String.split_on_char ' ' value |> List.filter (( <> ) "")
      | `List values ->
        values
        |> List.concat_map (fun value ->
            string path field value |> String.split_on_char ' '
            |> List.filter (( <> ) ""))
      | _ ->
        fail path
          (Printf.sprintf "field %S entries must be strings or arrays" field))
  | _ -> fail path (Printf.sprintf "field %S must be an array" field)

let dependency_name path field = function
  | `String value -> {name = value; features = None}
  | `Assoc fields -> (
    reject_duplicate_fields path "dependency" dependency_fields fields;
    match member "name" fields with
    | Some value ->
      let features =
        match optional_member "features" fields with
        | None -> None
        | Some value -> Some (strings path "features" value)
      in
      {name = string path "name" value; features}
    | None ->
      fail path
        (Printf.sprintf "an object in field %S is missing field \"name\"" field)
    )
  | _ ->
    fail path
      (Printf.sprintf "entries of field %S must be strings or objects" field)

let parse_dependencies path field fields =
  match optional_member field fields with
  | None -> []
  | Some (`List values) -> List.map (dependency_name path field) values
  | Some _ -> fail path (Printf.sprintf "field %S must be an array" field)

let dependency_alias path modern legacy fields =
  match (member modern fields, member legacy fields) with
  | Some _, Some _ ->
    fail path
      (Printf.sprintf "fields %S and %S cannot both be set" modern legacy)
  | Some _, None -> parse_dependencies path modern fields
  | None, Some _ -> parse_dependencies path legacy fields
  | None, None -> []

let rec sources_of_json path inherited_dir forced_dev inherited_feature =
  function
  | `String dir ->
    [
      {
        dir = Filename.concat inherited_dir dir;
        recurse = false;
        is_dev = Option.value forced_dev ~default:false;
        feature = inherited_feature;
      };
    ]
  | `Assoc fields ->
    reject_duplicate_fields path "source" source_fields fields;
    let dir =
      match member "dir" fields with
      | Some value -> Filename.concat inherited_dir (string path "dir" value)
      | None ->
        fail path "an object in field \"sources\" is missing field \"dir\""
    in
    let declared_dev =
      match optional_member "type" fields with
      | None -> false
      | Some (`String "dev") -> true
      | Some (`String _) -> false
      | Some _ -> fail path "field \"type\" in \"sources\" must be a string"
    in
    let is_dev = Option.value forced_dev ~default:declared_dev in
    let feature =
      match optional_member "feature" fields with
      | None -> inherited_feature
      | Some value -> Some (string path "feature" value)
    in
    let recurse, children =
      match optional_member "subdirs" fields with
      | None -> (false, [])
      | Some (`Bool value) -> (value, [])
      | Some (`List values) ->
        ( false,
          List.concat_map
            (sources_of_json path dir (Some is_dev) feature)
            values )
      | Some _ ->
        fail path
          "field \"subdirs\" in \"sources\" must be a boolean or an array"
    in
    {dir; recurse; is_dev; feature} :: children
  | _ ->
    fail path
      "field \"sources\" must be a string, an object, or an array of them"

let parse_sources path fields =
  match optional_member "sources" fields with
  | None -> []
  | Some (`List values) ->
    List.concat_map (sources_of_json path "" None None) values
  | Some value -> sources_of_json path "" None None value

let nested_unknown_fields parent supported = function
  | `Assoc fields ->
    fields
    |> List.filter_map (fun (name, _) ->
        if List.mem name supported then None
        else Some (Printf.sprintf "%s.?.%s" parent name))
  | _ -> []

let unknown_fields fields =
  fields
  |> List.concat_map (fun (name, value) ->
      match name with
      | "warnings" -> nested_unknown_fields name warning_fields.known value
      | "jsx" -> nested_unknown_fields name jsx_fields.known value
      | "gentypeconfig" -> nested_unknown_fields name gentype_fields.known value
      | "js-post-build" ->
        nested_unknown_fields name js_post_build_fields.known value
      | _ -> if List.mem name configuration_fields.known then [] else [name])

let unsupported_fields fields =
  unsupported_configuration_fields
  |> List.filter (fun field -> Option.is_some (member field fields))

let parse_package_spec path = function
  | `Assoc fields ->
    reject_duplicate_fields path "package-specs entry" package_spec_fields
      fields;
    let module_format =
      match member "module" fields with
      | Some (`String ("esmodule" | "es6")) -> Esmodule
      | Some (`String ("commonjs" | "cjs")) -> Commonjs
      | None ->
        fail path
          "an object in field \"package-specs\" is missing field \"module\""
      | Some value ->
        fail path
          (Printf.sprintf
             "unsupported module %s in field \"package-specs\"; expected \
              \"commonjs\" or \"esmodule\""
             (Yojson.Safe.to_string value))
    in
    let in_source =
      match member "in-source" fields with
      | None -> true
      | Some value -> bool path "in-source" value
    in
    let suffix =
      match optional_member "suffix" fields with
      | None -> None
      | Some value -> Some (string path "suffix" value)
    in
    {module_format; in_source; suffix}
  | _ ->
    fail path "field \"package-specs\" must be an object or an array of objects"

let package_specs_use_alias alias = function
  | `Assoc fields -> member "module" fields = Some (`String alias)
  | `List values ->
    List.exists
      (function
        | `Assoc fields -> member "module" fields = Some (`String alias)
        | _ -> false)
      values
  | _ -> false

let gentype_args path configured_suffix package_specs_value dependencies =
  function
  | `Assoc fields ->
    reject_duplicate_fields path "gentypeconfig" gentype_fields fields;
    let module_ =
      match optional_member "module" fields with
      | None -> (
        match package_specs_value with
        | Some (`Assoc package_spec) -> (
          match member "module" package_spec with
          | Some (`String ("esmodule" | "es6")) ->
            ["-bs-gentype-module"; "esmodule"]
          | Some (`String ("commonjs" | "cjs")) ->
            ["-bs-gentype-module"; "commonjs"]
          | _ -> [])
        | _ -> [])
      | Some (`String (("esmodule" | "commonjs") as value)) ->
        ["-bs-gentype-module"; value]
      | Some _ ->
        fail path
          "field \"gentypeconfig.module\" must be \"esmodule\" or \"commonjs\""
    in
    let module_resolution =
      match optional_member "moduleResolution" fields with
      | None -> []
      | Some (`String (("node" | "node16" | "bundler") as value)) ->
        ["-bs-gentype-module-resolution"; value]
      | Some _ ->
        fail path
          "field \"gentypeconfig.moduleResolution\" must be \"node\", \
           \"node16\", or \"bundler\""
    in
    let export_interfaces =
      match optional_member "exportInterfaces" fields with
      | None | Some (`Bool false) -> []
      | Some (`Bool true) -> ["-bs-gentype-export-interfaces"]
      | Some _ ->
        fail path "field \"gentypeconfig.exportInterfaces\" must be a boolean"
    in
    let generated_extension =
      match optional_member "generatedFileExtension" fields with
      | None -> []
      | Some value ->
        [
          "-bs-gentype-generated-extension";
          string path "gentypeconfig.generatedFileExtension" value;
        ]
    in
    let shims =
      let pairs =
        match member "shims" fields with
        | None -> []
        | Some (`Assoc values) ->
          reject_duplicates path "gentypeconfig.shims" values;
          List.map
            (fun (from_, target) ->
              (from_, string path "gentypeconfig.shims" target))
            values
        | Some (`List values) ->
          let pairs =
            List.map
              (fun value ->
                let value = string path "gentypeconfig.shims" value in
                match String.index_opt value '=' with
                | Some separator ->
                  let from_ = String.sub value 0 separator |> String.trim in
                  let target =
                    String.sub value (separator + 1)
                      (String.length value - separator - 1)
                    |> String.trim
                  in
                  (from_, target)
                | None -> fail path "gentypeconfig.shims entries must contain =")
              values
          in
          reject_duplicates path "gentypeconfig.shims" pairs;
          pairs
        | Some _ ->
          fail path "field \"gentypeconfig.shims\" must be an object or array"
      in
      pairs |> List.sort compare
      |> List.concat_map (fun (from_, target) ->
          ["-bs-gentype-shim"; from_ ^ "=" ^ target])
    in
    let debug =
      match member "debug" fields with
      | None -> []
      | Some (`Assoc values) ->
        reject_duplicates path "gentypeconfig.debug" values;
        values |> List.sort compare
        |> List.concat_map (fun (name, value) ->
            match value with
            | `Bool true -> ["-bs-gentype-debug"; name]
            | `Bool false -> []
            | _ -> fail path "gentypeconfig.debug values must be booleans")
      | Some _ -> fail path "field \"gentypeconfig.debug\" must be an object"
    in
    let suffix_args =
      match configured_suffix with
      | None -> []
      | Some suffix -> ["-bs-gentype-suffix"; suffix]
    in
    ["-bs-gentype"] @ module_ @ module_resolution @ export_interfaces
    @ generated_extension @ suffix_args @ shims @ debug
    @ List.concat_map
        (fun (dependency : dependency) -> ["-bs-gentype-dep"; dependency.name])
        dependencies
  | _ -> fail path "field \"gentypeconfig\" must be an object"
