open Ppxlib
open Ast_builder.Default
open Common

let prefix = "deserialize"
let var name i = Printf.sprintf "_%s%d" name i

let rec of_type ty =
  let loc = ty.ptyp_loc in
  match ty.ptyp_desc with
  | Ptyp_var name -> [%expr Serde.De.d [%e evar ~loc (param_var prefix name)]]
  | Ptyp_constr ({ txt = Lident "bool"; _ }, []) -> [%expr Serde.De.bool]
  | Ptyp_constr ({ txt = Lident "char"; _ }, []) -> [%expr Serde.De.char]
  | Ptyp_constr ({ txt = Lident "float"; _ }, []) -> [%expr Serde.De.float]
  | Ptyp_constr ({ txt = Lident "int"; _ }, []) -> [%expr Serde.De.int]
  | Ptyp_constr ({ txt = Lident "int32"; _ }, []) -> [%expr Serde.De.int32]
  | Ptyp_constr ({ txt = Lident "int64"; _ }, []) -> [%expr Serde.De.int64]
  | Ptyp_constr ({ txt = Lident "string"; _ }, []) -> [%expr Serde.De.string]
  | Ptyp_constr ({ txt = Lident "unit"; _ }, []) -> [%expr Serde.De.unit]
  | Ptyp_constr ({ txt = Lident "list"; _ }, [ arg ]) ->
      [%expr Serde.De.d (Serde.De.list [%e of_type arg])]
  | Ptyp_constr ({ txt = Lident "array"; _ }, [ arg ]) ->
      [%expr Serde.De.d (Serde.De.array [%e of_type arg])]
  | Ptyp_constr ({ txt = Lident "option"; _ }, [ arg ]) ->
      [%expr Serde.De.d (Serde.De.option [%e of_type arg])]
  | Ptyp_constr (lid, args) ->
      let fn = fn_of_longident ~loc prefix lid in
      let args = List.map (fun arg -> (Nolabel, of_type arg)) args in
      [%expr Serde.De.d [%e pexp_apply ~loc fn args]]
  | Ptyp_tuple tys ->
      [%expr
        Serde.De.d (fun _ctx ->
            Serde.De.sequence _ctx (fun ~size:_ _ctx ->
                [%e elements ~loc tys (fun tuple -> tuple)]))]
  | Ptyp_variant _ ->
      unsupported ~loc "polymorphic variants inside other types (name the type)"
  | Ptyp_arrow _ -> unsupported ~loc "function types"
  | _ -> unsupported ~loc "types of this form"

and elements ~loc tys build =
  let vars = List.mapi (fun i _ -> evar ~loc (var "e" i)) tys in
  let result = [%expr Ok [%e build (pexp_tuple ~loc vars)]] in
  List.fold_right
    (fun (i, ty) body ->
      bind ~loc
        (pvar ~loc (var "e" i))
        [%expr Serde.De.required_element _ctx [%e of_type ty]]
        body)
    (List.mapi (fun i ty -> (i, ty)) tys)
    result

let name_cases ?tag ~loc names ~unknown =
  let cases =
    List.mapi
      (fun i name ->
        case ~lhs:(pstring ~loc name) ~guard:None
          ~rhs:[%expr Ok [%e eint ~loc i]])
      names
  in
  pexp_match ~loc [%expr _str]
    (cases
    @ Option.to_list
        (Option.map
           (fun tag ->
             case ~lhs:(pstring ~loc tag) ~guard:None ~rhs:[%expr Ok (-1)])
           tag)
    @ [ case ~lhs:(ppat_any ~loc) ~guard:None ~rhs:unknown ])

let visitor ?tag ~loc names ~unknown =
  [%expr
    {
      Serde.Visitor.visit_string =
        (fun _ _str -> [%e name_cases ?tag ~loc names ~unknown]);
      visit_int =
        (fun _ _int ->
          if _int >= 0 && _int < [%e eint ~loc (List.length names)] then Ok _int
          else [%e unknown]);
    }]

let index_match ~loc scrutinee cases ~default =
  let cases =
    List.mapi (fun i rhs -> case ~lhs:(pint ~loc i) ~guard:None ~rhs) cases
  in
  pexp_match ~loc scrutinee
    (cases @ [ case ~lhs:(ppat_any ~loc) ~guard:None ~rhs:default ])

let fields ?tag ~loc attrs labels build =
  let labels =
    List.mapi
      (fun i label ->
        let label, attr = Attributes.of_field_attributes attrs label in
        (var "f" i, label, attr))
      labels
  in
  let names = List.map (fun (_, _, attr) -> attr.Attributes.name) labels in
  let unknown =
    if attrs.Attributes.deny_unknown_fields then [%expr Error `invalid_tag]
    else [%expr Ok (-1)]
  in
  let read_field (v, label, attr) =
    bind ~loc
      [%pat? _v]
      [%expr
        Serde.De.field _ctx
          [%e estring ~loc attr.Attributes.name]
          [%e of_type label.pld_type]]
      [%expr
        Stdlib.( := ) [%e evar ~loc v] (Some _v);
        _read ()]
  in
  let dispatch =
    index_match ~loc [%expr _field]
      (List.map read_field labels)
      ~default:
        (bind ~loc (punit ~loc) [%expr Serde.De.ignore_any _ctx]
           [%expr _read ()])
  in
  let record =
    pexp_record ~loc
      (List.map
         (fun (v, label, _) ->
           ({ loc; txt = Lident label.pld_name.txt }, evar ~loc v))
         labels)
      None
  in
  let unwrap (v, label, attr) body =
    let value = [%expr Stdlib.( ! ) [%e evar ~loc v]] in
    let pat = pvar ~loc v in
    match attr.Attributes.presence with
    | `required ->
        let msg =
          Printf.sprintf "missing field %S (%S)" attr.name label.pld_name.txt
        in
        [%expr
          match [%e value] with
          | None -> [%e str_error ~loc msg]
          | Some [%p pat] -> [%e body]]
    | `optional ->
        [%expr
          let [%p pat] = match [%e value] with Some v -> v | None -> None in
          [%e body]]
    | `with_default default ->
        [%expr
          let [%p pat] =
            match [%e value] with Some v -> v | None -> [%e default]
          in
          [%e body]]
  in
  let finish = List.fold_right unwrap labels [%expr Ok [%e build record]] in
  let read =
    [%expr
      let rec _read () =
        match Serde.De.next_field _ctx _visitor with
        | Error _err -> Error _err
        | Ok None -> Ok ()
        | Ok (Some _field) -> [%e dispatch]
      in
      [%e bind ~loc (punit ~loc) [%expr _read ()] finish]]
  in
  let body =
    List.fold_right
      (fun (v, _, _) body ->
        [%expr
          let [%p pvar ~loc v] = Stdlib.ref None in
          [%e body]])
      labels read
  in
  [%expr
    let _visitor = [%e visitor ?tag ~loc names ~unknown] in
    [%e body]]

let constructor ~loc td cstr arg = constrain td (constructor_expr ~loc cstr arg)

let newtype ~loc td cstr ty =
  bind ~loc
    [%pat? _v]
    [%expr [%e of_type ty] _ctx]
    [%expr Ok [%e constructor ~loc td cstr (Some [%expr _v])]]

let external_variant ~loc td attrs cstrs =
  let names = List.map (fun cstr -> cstr.json) cstrs in
  let payload cstr =
    let build arg = constructor ~loc td cstr (Some arg) in
    match cstr.args with
    | Pcstr_tuple [] ->
        bind ~loc (punit ~loc) [%expr Serde.De.unit_variant _ctx]
          [%expr Ok [%e constructor ~loc td cstr None]]
    | Pcstr_tuple [ ty ] ->
        [%expr
          Serde.De.newtype_variant _ctx (fun _ctx ->
              [%e newtype ~loc td cstr ty])]
    | Pcstr_tuple tys ->
        [%expr
          Serde.De.tuple_variant _ctx
            [%e eint ~loc (List.length tys)]
            (fun ~size:_ _ctx -> [%e elements ~loc tys build])]
    | Pcstr_record labels ->
        [%expr
          Serde.De.record_variant _ctx
            [%e eint ~loc (List.length labels)]
            (fun ~size:_ _ctx -> [%e fields ~loc attrs labels build])]
  in
  let dispatch =
    index_match ~loc [%expr _tag] (List.map payload cstrs)
      ~default:[%expr Error `invalid_tag]
  in
  [%expr
    let _visitor =
      [%e visitor ~loc names ~unknown:[%expr Error `invalid_tag]]
    in
    Serde.De.variant _ctx
      [%e estring ~loc td.ptype_name.txt]
      [%e elist ~loc (List.map (estring ~loc) names)]
      (fun _ctx ->
        [%e
          bind ~loc
            [%pat? _tag]
            [%expr Serde.De.identifier _ctx _visitor]
            dispatch])]

let adjacent_variant ~loc td attrs ~tag ~content cstrs =
  let names = List.map (fun cstr -> cstr.json) cstrs in
  let type_name = estring ~loc td.ptype_name.txt in
  let payload cstr =
    let build arg = constructor ~loc td cstr (Some arg) in
    match cstr.args with
    | Pcstr_tuple [] ->
        bind ~loc (punit ~loc) [%expr Serde.De.ignore_any _ctx]
          [%expr Ok [%e constructor ~loc td cstr None]]
    | Pcstr_tuple [ ty ] -> newtype ~loc td cstr ty
    | Pcstr_tuple tys ->
        [%expr
          Serde.De.sequence _ctx (fun ~size:_ _ctx ->
              [%e elements ~loc tys build])]
    | Pcstr_record labels ->
        [%expr
          Serde.De.record _ctx [%e type_name]
            [%e eint ~loc (List.length labels)]
            (fun _ctx -> [%e fields ~loc attrs labels build])]
  in
  let without_content cstr =
    match cstr.args with
    | Pcstr_tuple [] -> [%expr Ok [%e constructor ~loc td cstr None]]
    | _ ->
        str_error ~loc
          (Printf.sprintf "missing field %S for constructor %S" content
             cstr.json)
  in
  let invalid = [%expr Error `invalid_tag] in
  let skip_then next =
    bind ~loc (punit ~loc) [%expr Serde.De.ignore_any _ctx] next
  in
  let error fmt = Printf.ksprintf (str_error ~loc) fmt in
  [%expr
    let _visitor =
      [%e visitor ~loc [ tag; content ] ~unknown:[%expr Ok (-1)]]
    in
    let _read_tag _ctx =
      [%e
        bind ~loc
          [%pat? _str]
          [%expr Serde.De.string _ctx]
          (name_cases ~loc names
             ~unknown:(error "variant constructor not recognized"))]
    in
    let _read_content _tag _ctx =
      [%e
        index_match ~loc [%expr _tag] (List.map payload cstrs) ~default:invalid]
    in
    Serde.De.record _ctx [%e type_name] 2 (fun _ctx ->
        let rec _finish _value =
          match Serde.De.next_field _ctx _visitor with
          | Error _err -> Error _err
          | Ok None -> Ok _value
          | Ok (Some 0) -> [%e error "duplicate field %S" tag]
          | Ok (Some 1) -> [%e error "duplicate field %S" content]
          | Ok (Some _) -> [%e skip_then [%expr _finish _value]]
        in
        let rec _content _tag =
          match Serde.De.next_field _ctx _visitor with
          | Error _err -> Error _err
          | Ok None ->
              [%e
                index_match ~loc [%expr _tag]
                  (List.map without_content cstrs)
                  ~default:invalid]
          | Ok (Some 0) -> [%e error "duplicate field %S" tag]
          | Ok (Some 1) ->
              [%e
                bind ~loc
                  [%pat? _value]
                  [%expr
                    Serde.De.field _ctx [%e estring ~loc content]
                      (_read_content _tag)]
                  [%expr _finish _value]]
          | Ok (Some _) -> [%e skip_then [%expr _content _tag]]
        in
        let rec _start () =
          match Serde.De.next_field _ctx _visitor with
          | Error _err -> Error _err
          | Ok None -> [%e error "missing field %S" tag]
          | Ok (Some 0) ->
              [%e
                bind ~loc
                  [%pat? _tag]
                  [%expr Serde.De.field _ctx [%e estring ~loc tag] _read_tag]
                  [%expr _content _tag]]
          | Ok (Some 1) ->
              [%e
                error "field %S must appear first, found %S instead" tag content]
          | Ok (Some _) -> [%e skip_then [%expr _start ()]]
        in
        _start ())]

let internal_variant ~loc td attrs ~tag cstrs =
  let payload cstr =
    check_internal ~tag ~field_names:(Attributes.field_names attrs) cstr;
    let with_fields labels build =
      [%expr
        Serde.De.record _ctx
          [%e estring ~loc td.ptype_name.txt]
          [%e eint ~loc (List.length labels + 1)]
          (fun _ctx -> [%e fields ~tag ~loc attrs labels build])]
    in
    match cstr.args with
    | Pcstr_tuple [] -> with_fields [] (fun _ -> constructor ~loc td cstr None)
    | Pcstr_tuple (ty :: _) ->
        [%expr
          Serde.De.skip_tag _ctx ~tag:[%e estring ~loc tag] (fun _ctx ->
              [%e newtype ~loc td cstr ty])]
    | Pcstr_record labels ->
        with_fields labels (fun record ->
            constructor ~loc td cstr (Some record))
  in
  let cases =
    List.map
      (fun cstr ->
        case ~lhs:(pstring ~loc cstr.json) ~guard:None ~rhs:(payload cstr))
      cstrs
    @ [
        case ~lhs:(ppat_any ~loc) ~guard:None
          ~rhs:(str_error ~loc "variant constructor not recognized");
      ]
  in
  bind ~loc
    [%pat? _tag]
    [%expr Serde.De.tag _ctx [%e estring ~loc tag]]
    (pexp_match ~loc [%expr _tag] cases)

let variant ~loc td attrs cstrs =
  let attrs = { attrs with Attributes.rename_all = None } in
  match attrs.variant_tagging_mode with
  | `externally_tagged -> external_variant ~loc td attrs cstrs
  | `adjacently_tagged (tag, content) ->
      adjacent_variant ~loc td attrs ~tag ~content cstrs
  | `internally_tagged tag -> internal_variant ~loc td attrs ~tag cstrs
  | `untagged -> unsupported ~loc "untagged variants"

let body td =
  let loc = td.ptype_loc in
  let attrs = Attributes.of_record_attributes td.ptype_attributes in
  let body =
    match (td.ptype_kind, td.ptype_manifest) with
    | Ptype_record labels, _ ->
        [%expr
          Serde.De.record _ctx
            [%e estring ~loc td.ptype_name.txt]
            [%e eint ~loc (List.length labels)]
            (fun _ctx -> [%e fields ~loc attrs labels (constrain td)])]
    | Ptype_variant cstrs, _ -> variant ~loc td attrs (constructors attrs cstrs)
    | Ptype_abstract, Some { ptyp_desc = Ptyp_variant (rows, _, _); _ } ->
        variant ~loc td attrs (polymorphic_constructors attrs rows)
    | Ptype_abstract, Some ty -> [%expr [%e of_type ty] _ctx]
    | _ -> unsupported_decl td
  in
  [%expr fun _ctx -> [%e body]]

let register =
  generators ~prefix ~extra_vars:[]
    ~wrap:(fun ~loc ty -> [%type: [%t ty] Serde.De.t])
    body
