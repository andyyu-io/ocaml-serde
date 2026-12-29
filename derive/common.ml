open Ppxlib
open Ast_builder.Default

let bind ~loc pat expr body =
  [%expr
    match [%e expr] with Ok [%p pat] -> [%e body] | Error _err -> Error _err]

let str_error ~loc msg = [%expr Error (`Msg [%e estring ~loc msg])]

let unsupported ~loc what =
  Location.raise_errorf ~loc "[ppx_serde] %s are not supported" what

let fn_name prefix name = prefix ^ "_" ^ name

let fn_of_longident ~loc prefix lid =
  let txt =
    match lid.txt with
    | Lident name -> Lident (fn_name prefix name)
    | Ldot (path, name) -> Ldot (path, fn_name prefix name)
    | Lapply _ -> unsupported ~loc "functor applications in types"
  in
  pexp_ident ~loc { lid with txt }

let param_var prefix name = "_" ^ prefix ^ "_param_" ^ name

let params td =
  List.mapi
    (fun i (ty, _) ->
      match ty.ptyp_desc with
      | Ptyp_var name -> name
      | _ -> "serde_any_" ^ string_of_int i)
    td.ptype_params

let type_with_params td args =
  let loc = td.ptype_loc in
  ptyp_constr ~loc { loc; txt = Lident td.ptype_name.txt } args

let self_type td =
  let loc = td.ptype_loc in
  type_with_params td (List.map (fun _ -> ptyp_any ~loc) td.ptype_params)

let constrain td expr = pexp_constraint ~loc:td.ptype_loc expr (self_type td)

let fn_type td ~extra_vars ~wrap =
  let loc = td.ptype_loc in
  let params = params td in
  let vars = List.map (ptyp_var ~loc) params in
  let result = wrap ~loc (type_with_params td vars) in
  let ty =
    List.fold_right
      (fun var acc -> ptyp_arrow ~loc Nolabel (wrap ~loc var) acc)
      vars result
  in
  (params @ extra_vars, ty)

let binding td ~prefix ~extra_vars ~wrap body =
  let loc = td.ptype_loc in
  let vars, ty = fn_type td ~extra_vars ~wrap in
  let ty =
    match vars with
    | [] -> ty
    | _ -> ptyp_poly ~loc (List.map (fun txt -> { loc; txt }) vars) ty
  in
  let expr =
    List.fold_right
      (fun name acc ->
        pexp_fun ~loc Nolabel None (pvar ~loc (param_var prefix name)) acc)
      (params td) body
  in
  let pat =
    ppat_constraint ~loc (pvar ~loc (fn_name prefix td.ptype_name.txt)) ty
  in
  value_binding ~loc ~pat ~expr

let signature td ~prefix ~extra_vars ~wrap =
  let loc = td.ptype_loc in
  let _, ty = fn_type td ~extra_vars ~wrap in
  psig_value ~loc
    (value_description ~loc
       ~name:{ loc; txt = fn_name prefix td.ptype_name.txt }
       ~type_:ty ~prim:[])

let generators ~prefix ~extra_vars ~wrap body =
  let str ~loc ~path:_ (rec_flag, tds) =
    let bindings =
      List.map (fun td -> binding td ~prefix ~extra_vars ~wrap (body td)) tds
    in
    [ pstr_value ~loc (really_recursive rec_flag tds) bindings ]
  in
  let sig_ ~loc:_ ~path:_ (_, tds) =
    List.map (signature ~prefix ~extra_vars ~wrap) tds
  in
  Deriving.add prefix
    ~str_type_decl:(Deriving.Generator.make_noarg str)
    ~sig_type_decl:(Deriving.Generator.make_noarg sig_)

let unsupported_decl td =
  let loc = td.ptype_loc in
  match td.ptype_kind with
  | Ptype_open -> unsupported ~loc "extensible types"
  | _ -> unsupported ~loc "abstract types"

type constructor = {
  label : string;
  json : string;
  args : constructor_arguments;
  polymorphic : bool;
  loc : location;
}

let constructors attrs cstrs =
  List.map
    (fun cstr ->
      let loc = cstr.pcd_loc in
      if Option.is_some cstr.pcd_res then unsupported ~loc "GADT constructors";
      let label = cstr.pcd_name.txt in
      {
        label;
        json = Attributes.constructor_name attrs ~name:label cstr.pcd_attributes;
        args = cstr.pcd_args;
        polymorphic = false;
        loc;
      })
    cstrs

let polymorphic_constructors attrs rows =
  List.map
    (fun row ->
      let loc = row.prf_loc in
      match row.prf_desc with
      | Rtag ({ txt = label; _ }, _, (([] | [ _ ]) as args)) ->
          {
            label;
            json =
              Attributes.constructor_name attrs ~name:label row.prf_attributes;
            args = Pcstr_tuple args;
            polymorphic = true;
            loc;
          }
      | Rtag _ -> unsupported ~loc "conjunctive polymorphic variants"
      | Rinherit _ -> unsupported ~loc "inherited polymorphic variants")
    rows

let constructor_pattern ~loc cstr arg =
  if cstr.polymorphic then ppat_variant ~loc cstr.label arg
  else ppat_construct ~loc { loc; txt = Lident cstr.label } arg

let constructor_expr ~loc cstr arg =
  if cstr.polymorphic then pexp_variant ~loc cstr.label arg
  else pexp_construct ~loc { loc; txt = Lident cstr.label } arg

let check_internal ~tag ~field_names cstr =
  let loc = cstr.loc in
  match cstr.args with
  | Pcstr_tuple [] -> ()
  | Pcstr_tuple
      [
        {
          ptyp_desc =
            ( Ptyp_tuple _
            | Ptyp_constr
                ( {
                    txt =
                      Lident
                        ( "bool" | "char" | "float" | "int" | "int32" | "int64"
                        | "string" | "unit" | "list" | "array" | "option" );
                    _;
                  },
                  _ ) );
          _;
        };
      ] ->
      unsupported ~loc "non-record arguments in internally tagged variants"
  | Pcstr_tuple [ _ ] -> ()
  | Pcstr_tuple _ ->
      unsupported ~loc "multiple arguments in internally tagged variants"
  | Pcstr_record labels ->
      if List.mem tag (field_names labels) then
        Location.raise_errorf ~loc
          "[ppx_serde] field %S conflicts with the variant tag" tag
