open Ppxlib

type type_attributes = {
  rename : string;
  variant_tagging_mode :
    [ `externally_tagged
    | `internally_tagged of string
    | `adjacently_tagged of string * string
    | `untagged ];
  rename_all :
    [ `lowercase
    | `UPPERCASE
    | `camelCase
    | `PascalCase
    | `snake_case
    | `SCREAMING_SNAKE_CASE
    | `kebab_case
    | `SCREAMING_KEBAB_CASE ]
    option;
  deny_unknown_fields : bool;
  skip_none : bool;
}

type field_attributes = {
  name : string;
  presence : [ `required | `optional | `with_default of Parsetree.expression ];
  skip_none : bool;
}

(* deserialize_ignored_any *)
let of_record_attributes attributes =
  (* Field defaults *)
  let rename_all = ref None in
  let deny_unknown_fields = ref false in
  let skip_none = ref false in
  let variant_tagging_mode = ref `externally_tagged in
  (* Retrieve fields *)
  let serde_attr =
    List.find_opt (fun attr -> attr.attr_name.txt = "serde") attributes
  in
  Option.iter
    (fun attr ->
      match attr.attr_payload with
      | PStr
          [
            {
              pstr_desc =
                Pstr_eval ({ pexp_desc = Pexp_record (fields, _); _ }, _);
              _;
            };
          ] ->
          List.iter
            (function
              | ( { txt = Lident "tag"; _ },
                  { pexp_desc = Pexp_constant (Pconst_string (s, _, _)); _ } )
                ->
                  variant_tagging_mode := `internally_tagged s
              | ( { txt = Lident "content"; _ },
                  { pexp_desc = Pexp_constant (Pconst_string (s, _, _)); _ } )
                ->
                  let new_mode =
                    match !variant_tagging_mode with
                    | `internally_tagged t -> `adjacently_tagged (t, s)
                    | _ ->
                        failwith
                          "[ppx_serde] You can only use the 'content' \
                           attribute after the 'tag' attribute."
                  in
                  variant_tagging_mode := new_mode
              | { txt = Lident "untagged"; _ }, [%expr true] ->
                  variant_tagging_mode := `untagged
              | { txt = Lident "deny_unknown_fields"; _ }, [%expr true] ->
                  deny_unknown_fields := true
              | { txt = Lident "deny_unknown_fields"; _ }, [%expr false] ->
                  deny_unknown_fields := false
              | { txt = Lident "skip_none"; _ }, [%expr true] ->
                  skip_none := true
              | { txt = Lident "skip_none"; _ }, [%expr false] ->
                  skip_none := false
              | { txt = Lident "rename_all"; _ }, expr ->
                  let rename_value =
                    match expr with
                    | [%expr "none"] -> None
                    | [%expr "lowercase"] -> Some `lowercase
                    | [%expr "UPPERCASE"] -> Some `UPPERCASE
                    | [%expr "kebab-case"] -> Some `kebab_case
                    | [%expr "camelCase"] -> Some `camelCase
                    | [%expr "bestCase"] -> Some `camelCase
                    | [%expr "PascalCase"] -> Some `PascalCase
                    | [%expr "snake_case"] -> Some `snake_case
                    | [%expr "SCREAMING_SNAKE_CASE"] ->
                        Some `SCREAMING_SNAKE_CASE
                    | [%expr "SCREAMING-KEBAB-CASE"] ->
                        Some `SCREAMING_KEBAB_CASE
                    | _ ->
                        failwith
                          (Format.asprintf
                             "[ppx_serde] Unknown rename_all value '%a'"
                             Pprintast.expression expr)
                  in
                  rename_all := rename_value
              | { txt = Lident txt; _ }, _ ->
                  failwith
                    (Format.sprintf "[ppx_serde] Unknown attribute %S" txt)
              | _ -> ())
            fields
      | _ -> ())
    serde_attr;
  {
    rename = "";
    variant_tagging_mode = !variant_tagging_mode;
    rename_all = !rename_all;
    deny_unknown_fields = !deny_unknown_fields;
    skip_none = !skip_none;
  }

let words name =
  let buf = Buffer.create 16 in
  String.iteri
    (fun i char ->
      let after_lowercase =
        i > 0
        &&
        match name.[i - 1] with
        | 'a' .. 'z' | '0' .. '9' -> true
        | _ -> false
      in
      if
        after_lowercase
        && Char.uppercase_ascii char = char
        && char <> '_'
        && Char.lowercase_ascii char <> char
      then Buffer.add_char buf '_';
      Buffer.add_char buf char)
    name;
  String.split_on_char '_' (Buffer.contents buf)
  |> List.filter (fun word -> word <> "")
  |> List.map String.lowercase_ascii

let apply_case case name =
  let capitalized () =
    String.concat "" (List.map String.capitalize_ascii (words name))
  in
  match case with
  | `lowercase -> String.lowercase_ascii name
  | `UPPERCASE -> String.uppercase_ascii name
  | `PascalCase -> capitalized ()
  | `camelCase -> String.uncapitalize_ascii (capitalized ())
  | `snake_case -> String.concat "_" (words name)
  | `SCREAMING_SNAKE_CASE ->
      String.uppercase_ascii (String.concat "_" (words name))
  | `kebab_case -> String.concat "-" (words name)
  | `SCREAMING_KEBAB_CASE ->
      String.uppercase_ascii (String.concat "-" (words name))

let default_name type_attributes name =
  match type_attributes.rename_all with
  | Some case -> apply_case case name
  | None -> name

let options attributes =
  match List.find_opt (fun attr -> attr.attr_name.txt = "serde") attributes with
  | None -> []
  | Some
      {
        attr_payload =
          PStr
            [
              {
                pstr_desc =
                  Pstr_eval ({ pexp_desc = Pexp_record (fields, None); _ }, _);
                _;
              };
            ];
        _;
      } ->
      fields
  | Some { attr_loc; _ } ->
      Location.raise_errorf ~loc:attr_loc
        "[ppx_serde] expected a record of options"

let unknown_option ({ txt; loc } : longident_loc) =
  Location.raise_errorf ~loc "[ppx_serde] unknown or invalid option %S"
    (Longident.name txt)

let constructor_name type_attributes ~name attributes =
  List.fold_left
    (fun _ -> function
      | ( { txt = Lident "rename"; _ },
          { pexp_desc = Pexp_constant (Pconst_string (name, _, _)); _ } ) ->
          name
      | option, _ -> unknown_option option)
    (default_name type_attributes name)
    (options attributes)

let of_field_attributes type_attributes lbl =
  let is_option =
    match lbl.pld_type.ptyp_desc with
    | Ptyp_constr ({ txt = Lident "option"; _ }, _) -> true
    | _ -> false
  in
  let default =
    {
      name = default_name type_attributes lbl.pld_name.txt;
      presence = (if is_option then `optional else `required);
      skip_none = is_option && type_attributes.skip_none;
    }
  in
  let attributes =
    List.fold_left
      (fun attributes -> function
        | ( { txt = Lident "rename"; _ },
            { pexp_desc = Pexp_constant (Pconst_string (name, _, _)); _ } ) ->
            { attributes with name }
        | { txt = Lident "default"; _ }, expr ->
            { attributes with presence = `with_default expr }
        | { txt = Lident "skip_none"; _ }, [%expr false] ->
            { attributes with skip_none = false }
        | { txt = Lident "skip_none"; loc }, [%expr true] ->
            if is_option then { attributes with skip_none = true }
            else
              Location.raise_errorf ~loc
                "[ppx_serde] skip_none needs an option field"
        | option, _ -> unknown_option option)
      default
      (options lbl.pld_attributes)
  in
  (lbl, attributes)

let field_names type_attributes labels =
  List.map
    (fun label -> (snd (of_field_attributes type_attributes label)).name)
    labels
