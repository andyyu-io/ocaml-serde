open Ppxlib
open Ast_builder.Default
open Common

let prefix = "serialize"
let var name i = Printf.sprintf "_%s%d" name i

let rec sequence_all ~loc = function
  | [] -> [%expr Ok ()]
  | [ last ] -> last
  | expr :: rest -> bind ~loc (punit ~loc) expr (sequence_all ~loc rest)

let rec of_type ty =
  let loc = ty.ptyp_loc in
  match ty.ptyp_desc with
  | Ptyp_var name -> [%expr Serde.Ser.s [%e evar ~loc (param_var prefix name)]]
  | Ptyp_constr ({ txt = Lident "bool"; _ }, []) -> [%expr Serde.Ser.bool]
  | Ptyp_constr ({ txt = Lident "char"; _ }, []) -> [%expr Serde.Ser.char]
  | Ptyp_constr ({ txt = Lident "float"; _ }, []) -> [%expr Serde.Ser.float]
  | Ptyp_constr ({ txt = Lident "int"; _ }, []) -> [%expr Serde.Ser.int]
  | Ptyp_constr ({ txt = Lident "int32"; _ }, []) -> [%expr Serde.Ser.int32]
  | Ptyp_constr ({ txt = Lident "int64"; _ }, []) -> [%expr Serde.Ser.int64]
  | Ptyp_constr ({ txt = Lident "string"; _ }, []) -> [%expr Serde.Ser.string]
  | Ptyp_constr ({ txt = Lident "unit"; _ }, []) -> [%expr Serde.Ser.unit]
  | Ptyp_constr ({ txt = Lident "list"; _ }, [ arg ]) ->
      [%expr Serde.Ser.s (Serde.Ser.list [%e of_type arg])]
  | Ptyp_constr ({ txt = Lident "array"; _ }, [ arg ]) ->
      [%expr Serde.Ser.s (Serde.Ser.array [%e of_type arg])]
  | Ptyp_constr ({ txt = Lident "option"; _ }, [ arg ]) ->
      [%expr Serde.Ser.s (Serde.Ser.option [%e of_type arg])]
  | Ptyp_constr (lid, args) ->
      let fn = fn_of_longident ~loc prefix lid in
      let args = List.map (fun arg -> (Nolabel, of_type arg)) args in
      [%expr Serde.Ser.s [%e pexp_apply ~loc fn args]]
  | Ptyp_tuple tys ->
      let pat =
        ppat_tuple ~loc (List.mapi (fun i _ -> pvar ~loc (var "e" i)) tys)
      in
      [%expr fun [%p pat] _ctx -> [%e tuple ~loc "e" tys]]
  | Ptyp_variant _ ->
      unsupported ~loc "polymorphic variants inside other types (name the type)"
  | Ptyp_arrow _ -> unsupported ~loc "function types"
  | _ -> unsupported ~loc "types of this form"

and elements ~loc name tys =
  sequence_all ~loc
    (List.mapi
       (fun i ty ->
         [%expr
           Serde.Ser.element _ctx ([%e of_type ty] [%e evar ~loc (var name i)])])
       tys)

and tuple ~loc name tys =
  [%expr
    Serde.Ser.sequence _ctx
      [%e eint ~loc (List.length tys)]
      (fun _ctx -> [%e elements ~loc name tys])]

let field_value ~loc record label =
  pexp_field ~loc record { loc; txt = Lident label.pld_name.txt }

let fields ~loc attrs record labels =
  sequence_all ~loc
    (List.map
       (fun label ->
         let label, attr = Attributes.of_field_attributes attrs label in
         let value = field_value ~loc record label in
         let field =
           [%expr
             Serde.Ser.field _ctx
               [%e estring ~loc attr.Attributes.name]
               ([%e of_type label.pld_type] [%e value])]
         in
         if attr.skip_none then
           [%expr match [%e value] with None -> Ok () | Some _ -> [%e field]]
         else field)
       labels)

let field_count ?(extra = 0) ~loc attrs record labels =
  let optional, always =
    List.partition
      (fun label ->
        (snd (Attributes.of_field_attributes attrs label)).skip_none)
      labels
  in
  List.fold_left
    (fun count label ->
      [%expr
        Stdlib.( + ) [%e count]
          (match [%e field_value ~loc record label] with
          | None -> 0
          | Some _ -> 1)])
    (eint ~loc (List.length always + extra))
    optional

let external_payload ~loc td attrs idx cstr =
  let type_name = estring ~loc td.ptype_name.txt in
  let idx = eint ~loc idx in
  let name = estring ~loc cstr.json in
  match cstr.args with
  | Pcstr_tuple [] ->
      [%expr Serde.Ser.unit_variant _ctx [%e type_name] [%e idx] [%e name]]
  | Pcstr_tuple [ ty ] ->
      [%expr
        Serde.Ser.newtype_variant _ctx [%e type_name] [%e idx] [%e name]
          ([%e of_type ty] _v0)]
  | Pcstr_tuple tys ->
      [%expr
        Serde.Ser.tuple_variant _ctx [%e type_name] [%e idx] [%e name]
          [%e eint ~loc (List.length tys)]
          (fun _ctx -> [%e elements ~loc "v" tys])]
  | Pcstr_record labels ->
      [%expr
        Serde.Ser.record_variant _ctx [%e type_name] [%e idx] [%e name]
          [%e field_count ~loc attrs [%expr _r] labels]
          (fun _ctx -> [%e fields ~loc attrs [%expr _r] labels])]

let adjacent_payload ~loc td attrs ~tag ~content cstr =
  let type_name = estring ~loc td.ptype_name.txt in
  let tag_field =
    [%expr
      Serde.Ser.field _ctx [%e estring ~loc tag]
        (Serde.Ser.string [%e estring ~loc cstr.json])]
  in
  let with_content payload =
    [%expr
      Serde.Ser.record _ctx [%e type_name] 2 (fun _ctx ->
          [%e
            bind ~loc (punit ~loc) tag_field
              [%expr
                Serde.Ser.field _ctx [%e estring ~loc content] [%e payload]]])]
  in
  match cstr.args with
  | Pcstr_tuple [] ->
      [%expr
        Serde.Ser.record _ctx [%e type_name] 1 (fun _ctx -> [%e tag_field])]
  | Pcstr_tuple [ ty ] -> with_content [%expr [%e of_type ty] _v0]
  | Pcstr_tuple tys -> with_content [%expr fun _ctx -> [%e tuple ~loc "v" tys]]
  | Pcstr_record labels ->
      with_content
        [%expr
          fun _ctx ->
            Serde.Ser.record _ctx [%e type_name]
              [%e field_count ~loc attrs [%expr _r] labels]
              (fun _ctx -> [%e fields ~loc attrs [%expr _r] labels])]

let internal_payload ~loc td attrs ~tag cstr =
  check_internal ~tag ~field_names:(Attributes.field_names attrs) cstr;
  let name = estring ~loc cstr.json in
  let with_fields labels =
    let tag_field =
      [%expr
        Serde.Ser.field _ctx [%e estring ~loc tag] (Serde.Ser.string [%e name])]
    in
    [%expr
      Serde.Ser.record _ctx
        [%e estring ~loc td.ptype_name.txt]
        [%e field_count ~extra:1 ~loc attrs [%expr _r] labels]
        (fun _ctx ->
          [%e
            bind ~loc (punit ~loc) tag_field
              (fields ~loc attrs [%expr _r] labels)])]
  in
  match cstr.args with
  | Pcstr_tuple [] -> with_fields []
  | Pcstr_tuple (ty :: _) ->
      [%expr
        Serde.Ser.tagged _ctx ~tag:[%e estring ~loc tag] ~name:[%e name]
          ([%e of_type ty] _v0)]
  | Pcstr_record labels -> with_fields labels

let variant ~loc td attrs cstrs =
  let attrs = { attrs with Attributes.rename_all = None } in
  let payload =
    match attrs.Attributes.variant_tagging_mode with
    | `externally_tagged -> external_payload ~loc td attrs
    | `adjacently_tagged (tag, content) ->
        fun _ -> adjacent_payload ~loc td attrs ~tag ~content
    | `internally_tagged tag -> fun _ -> internal_payload ~loc td attrs ~tag
    | `untagged -> unsupported ~loc "untagged variants"
  in
  let case idx cstr =
    let arg =
      match cstr.args with
      | Pcstr_tuple [] -> None
      | Pcstr_tuple tys ->
          Some
            (ppat_tuple ~loc (List.mapi (fun i _ -> pvar ~loc (var "v" i)) tys))
      | Pcstr_record _ -> Some (pvar ~loc "_r")
    in
    case
      ~lhs:(constructor_pattern ~loc cstr arg)
      ~guard:None ~rhs:(payload idx cstr)
  in
  pexp_match ~loc (constrain td [%expr _t]) (List.mapi case cstrs)

let body td =
  let loc = td.ptype_loc in
  let attrs = Attributes.of_record_attributes td.ptype_attributes in
  let body =
    match (td.ptype_kind, td.ptype_manifest) with
    | Ptype_record labels, _ ->
        [%expr
          Serde.Ser.record _ctx
            [%e estring ~loc td.ptype_name.txt]
            [%e field_count ~loc attrs (constrain td [%expr _t]) labels]
            (fun _ctx ->
              [%e fields ~loc attrs (constrain td [%expr _t]) labels])]
    | Ptype_variant cstrs, _ -> variant ~loc td attrs (constructors attrs cstrs)
    | Ptype_abstract, Some { ptyp_desc = Ptyp_variant (rows, _, _); _ } ->
        variant ~loc td attrs (polymorphic_constructors attrs rows)
    | Ptype_abstract, Some ty -> [%expr [%e of_type ty] _t _ctx]
    | _ -> unsupported_decl td
  in
  [%expr fun _t _ctx -> [%e body]]

let register =
  generators ~prefix ~extra_vars:[ "serde_state" ]
    ~wrap:(fun ~loc ty -> [%type: ([%t ty], 'serde_state, unit) Serde.Ser.t])
    body
