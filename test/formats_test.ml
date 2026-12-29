open Types

let failures = ref 0

let check name ok detail =
  if not ok then (
    incr failures;
    Printf.printf "FAIL %s: %s\n%!" name detail)

let show = function
  | Ok _ -> "Ok"
  | Error err -> Format.asprintf "Error %a" Serde.pp_err err

let json name ser de value expected =
  match Serde_yojson.to_string ser value with
  | Error _ as err -> check name false (show err)
  | Ok out ->
      check name (out = expected) out;
      (match Yojson.Safe.from_string out with
      | _ -> ()
      | exception Yojson.Json_error msg -> check name false msg);
      let back = Serde_yojson.of_string de out in
      check name (back = Ok value) (show back);
      let pretty = Yojson.Safe.pretty_to_string (Yojson.Safe.from_string out) in
      let back = Serde_yojson.of_string de pretty in
      check (name ^ " pretty") (back = Ok value) (show back)

let sexp name ser de sexp_of value =
  match Serde_sexp.to_string ser value with
  | Error _ as err -> check name false (show err)
  | Ok out ->
      let expected = sexp_of value in
      let actual = Sexplib.Sexp.of_string out in
      check name (Sexplib.Sexp.equal actual expected) out;
      List.iter
        (fun text ->
          let back = Serde_sexp.of_string de text in
          check name (back = Ok value) (text ^ " => " ^ show back))
        [
          out;
          Sexplib.Sexp.to_string_mach expected;
          Sexplib.Sexp.to_string_hum expected;
        ]

let both name ser_json de_json ser_sexp de_sexp sexp_of value expected =
  json (name ^ " json") ser_json de_json value expected;
  sexp (name ^ " sexp") ser_sexp de_sexp sexp_of value

let rejects name f =
  match f () with
  | result -> check name (Result.is_error result) "accepted"
  | exception exn -> check name false ("raised " ^ Printexc.to_string exn)

let () =
  List.iter
    (fun (s, expected) ->
      both "string" serialize_s deserialize_s serialize_s deserialize_s
        sexp_of_s { s } expected)
    [
      ("hi", {|{"s":"hi"}|});
      ("caf\xc3\xa9", "{\"s\":\"caf\xc3\xa9\"}");
      ("a\x01b", {|{"s":"a\|} ^ {|u0001b"}|});
      ("a\"b\n\\c", {|{"s":"a\"b\n\\c"}|});
      ("", {|{"s":""}|});
      ("; #| (", {|{"s":"; #| ("}|});
    ];
  List.iter
    (fun (f, expected) ->
      both "float" serialize_f deserialize_f serialize_f deserialize_f sexp_of_f
        { f } expected)
    [
      (1.0, {|{"f":1.0}|});
      (0.1 +. 0.2, {|{"f":0.30000000000000004}|});
      (-1e300, {|{"f":-1e+300}|});
    ];
  both "prims" serialize_prims deserialize_prims serialize_prims
    deserialize_prims sexp_of_prims
    { b = true; c = 'x'; u = (); i32 = Int32.min_int; i64 = Int64.max_int }
    {|{"b":true,"c":"x","u":null,"i32":-2147483648,"i64":9223372036854775807}|};
  both "option" serialize_o deserialize_o serialize_o deserialize_o sexp_of_o
    { a = 1; o = None } {|{"a":1,"o":null}|};
  both "option some" serialize_o deserialize_o serialize_o deserialize_o
    sexp_of_o { a = 1; o = Some 2 } {|{"a":1,"o":2}|};
  both "variants" serialize_vs deserialize_vs serialize_vs deserialize_vs
    sexp_of_vs
    [ U; N 1; T (1, "x"); R { a = 1; b = "y" }; U ]
    {|["U",{"N":1},{"T":[1,"x"]},{"R":{"a":1,"b":"y"}},"U"]|};
  both "tree" serialize_tree deserialize_tree serialize_tree deserialize_tree
    sexp_of_tree
    (Node [ Leaf; Node []; Node [ Leaf; Leaf ] ])
    {|{"Node":["Leaf",{"Node":[]},{"Node":["Leaf","Leaf"]}]}|};
  both "mutual" serialize_even deserialize_even serialize_even deserialize_even
    sexp_of_even
    (Even { pred = Even { pred = Zero } })
    {|{"Even":{"pred":{"Even":{"pred":"Zero"}}}}|};
  both "boxes" serialize_boxes deserialize_boxes serialize_boxes
    deserialize_boxes sexp_of_boxes
    { ints = { v = 1 }; strings = [ { v = "a" }; { v = "b" } ] }
    {|{"ints":{"v":1},"strings":[{"v":"a"},{"v":"b"}]}|};
  both "either"
    Serde.(serialize_either Ser.int Ser.string)
    Serde.(deserialize_either De.int De.string)
    Serde.(serialize_either Ser.int Ser.string)
    Serde.(deserialize_either De.int De.string)
    Sexplib.Std.(sexp_of_either sexp_of_int sexp_of_string)
    (Right "x") {|{"Right":"x"}|};
  both "chain"
    Serde.(serialize_chain Ser.int)
    Serde.(deserialize_chain De.int)
    Serde.(serialize_chain Ser.int)
    Serde.(deserialize_chain De.int)
    Sexplib.Std.(sexp_of_chain sexp_of_int)
    (Link (1, Link (2, End)))
    {|{"Link":[1,{"Link":[2,"End"]}]}|};
  both "non-regular"
    Serde.(serialize_nested Ser.int)
    Serde.(deserialize_nested De.int)
    Serde.(serialize_nested Ser.int)
    Serde.(deserialize_nested De.int)
    Sexplib.Std.(sexp_of_nested sexp_of_int)
    (Deep (Flat [ 1; 2 ]))
    {|{"Deep":{"Flat":[1,2]}}|};
  both "tuples" serialize_tuples deserialize_tuples serialize_tuples
    deserialize_tuples sexp_of_tuples
    { pair = (1, "a"); triples = [ (1, 2, true); (3, 4, false) ] }
    {|{"pair":[1,"a"],"triples":[[1,2,true],[3,4,false]]}|};
  both "shadowing" serialize_shadowing deserialize_shadowing serialize_shadowing
    deserialize_shadowing sexp_of_shadowing
    { string = "s"; int = 1; list = [ 1; 2 ]; ctx = true; invalid_tag = "t" }
    {|{"string":"s","int":1,"list":[1,2],"ctx":true,"invalid_tag":"t"}|};
  json "same field" serialize_same_a deserialize_same_a { same = 1 }
    {|{"same":1}|};
  json "documented" serialize_documented deserialize_documented
    { field = 1; other = 2 } {|{"renamed":1,"other":2}|};
  check "default"
    (Serde_yojson.of_string deserialize_documented {|{"renamed":1}|}
    = Ok { field = 1; other = 7 })
    "default not applied";
  List.iter
    (fun (value, expected) ->
      json "tagged" serialize_tagged deserialize_tagged value expected;
      let out = Result.get_ok (Serde_sexp.to_string serialize_tagged value) in
      check "tagged sexp"
        (Serde_sexp.of_string deserialize_tagged out = Ok value)
        out)
    [
      (Unit, {|{"t":"Unit"}|});
      (One 1, {|{"t":"One","c":1}|});
      (Two (1, { s = "x" }), {|{"t":"Two","c":[1,{"s":"x"}]}|});
      (Rec { x = 1 }, {|{"t":"Rec","c":{"x":1}}|});
    ];
  check "tagged with unknown fields"
    (Serde_yojson.of_string deserialize_tagged
       {|{"z":[1],"t":"One","y":{},"c":1,"x":null}|}
    = Ok (One 1))
    "rejected"

let () =
  let ok name de input expected =
    let actual = Serde_yojson.of_string de input in
    check name (actual = Ok expected) (show actual)
  in
  ok "whitespace" deserialize_l {| { "x" : [ { "s" : "max" } , {"s":"b"} ] } |}
    { x = [ { s = "max" }; { s = "b" } ] };
  ok "empty list" deserialize_l {|{ "x": [ ] }|} { x = [] };
  ok "reordered" deserialize_o {|{"o":2,"a":1}|} { a = 1; o = Some 2 };
  ok "missing option" deserialize_o {|{"a":1}|} { a = 1; o = None };
  ok "unknown field" deserialize_o {|{"a":1,"zz":[1,{"q":2}],"o":1}|}
    { a = 1; o = Some 1 };
  ok "int as float" deserialize_f {|{"f":1}|} { f = 1.0 };
  List.iter
    (fun input ->
      rejects ("json o " ^ input) (fun () ->
          Serde_yojson.of_string deserialize_o input))
    [
      "";
      "[1]";
      "null";
      {|{"a":1|};
      {|{"a":1} garbage|};
      {|{"a":"str"}|};
      {|{"o":1}|};
      {|{"a":1,}|};
      {|{"a" 1}|};
      {|{"a":1 "o":2}|};
      {|{"a":1]|};
      {|{"a":12345678901234567890}|};
      {|{,"a":1}|};
    ];
  List.iter
    (fun input ->
      rejects ("json v " ^ input) (fun () ->
          Serde_yojson.of_string deserialize_v input))
    [
      {|"X"|};
      {|"N"|};
      {|"N":1|};
      {|{"N":1,"U":2}|};
      {|{"T":[1]}|};
      {|{"T":[1,"x",2]}|};
      {|{"U":1}|};
      {|{"N"}|};
      {|{}|};
      "3";
    ];
  List.iter
    (fun float ->
      rejects "nan" (fun () -> Serde_yojson.to_string serialize_f { f = float }))
    [ Float.nan; Float.infinity ];
  rejects "int32 range" (fun () ->
      Serde_yojson.of_string Serde.De.int32 "2147483648");
  rejects "int64 range" (fun () ->
      Serde_yojson.of_string Serde.De.int64 "9223372036854775808");
  rejects "int16 range" (fun () ->
      Serde_yojson.of_string Serde.De.int16 "40000");
  List.iter
    (fun input ->
      rejects ("tagged " ^ input) (fun () ->
          Serde_yojson.of_string deserialize_tagged input))
    [ {|{"t":"One"}|}; {|{"c":1,"t":"One"}|}; {|{"t":"Q"}|}; "{}" ]

let () =
  let actual =
    Serde_sexp.of_string deserialize_o
      "; c\n((a #| x #| y |# |# 1) #;(zz 1) (zz (1 (2))) (o (2)))"
  in
  check "sexp comments" (actual = Ok { a = 1; o = Some 2 }) (show actual);
  List.iter
    (fun input ->
      rejects ("sexp o " ^ input) (fun () ->
          Serde_sexp.of_string deserialize_o input))
    [
      "";
      "a";
      "((a 1)";
      "((a 1)) x";
      "((a x))";
      "((a 1 2))";
      "((a))";
      "(a 1)";
      "((a \"1))";
      "((a 1) #| )";
      "((o ()))";
    ];
  List.iter
    (fun input ->
      rejects ("sexp v " ^ input) (fun () ->
          Serde_sexp.of_string deserialize_v input))
    [
      "X"; "N"; "(U)"; "(N)"; "(N 1 2)"; "(T 1)"; "(T 1 x 2)"; "()"; "(R (a 1))";
    ]

let () =
  let value = List.init 20_000 (fun i -> { s = string_of_int i ^ "\n" }) in
  let out = Result.get_ok (Serde_yojson.to_string serialize_l { x = value }) in
  let path = Filename.temp_file "serde" ".json" in
  Out_channel.with_open_bin path (fun oc -> output_string oc out);
  let back =
    In_channel.with_open_bin path (Serde_yojson.of_channel deserialize_l)
  in
  Sys.remove path;
  check "channel" (back = Ok { x = value }) (show back)

let () =
  let strict = { id = 1; items = [ { s = "a" }; { s = "b" } ] } in
  let cases =
    [
      (Nothing, {|{"type":"Nothing"}|}, "((type Nothing))");
      ( Strict strict,
        {|{"type":"Strict","id":1,"items":[{"s":"a"},{"s":"b"}]}|},
        "((type Strict) (id 1) (items (((s a)) ((s b)))))" );
      (Boxed { v = 3 }, {|{"type":"Boxed","v":3}|}, "((type Boxed) (v 3))");
      ( Inline { y = 1; next = Some (Inline { y = 2; next = None }) },
        {|{"type":"Inline","y":1,"next":{"type":"Inline","y":2,"next":null}}|},
        "((type Inline) (y 1) (next (((type Inline) (y 2) (next ())))))" );
    ]
  in
  List.iter
    (fun (value, expected_json, expected_sexp) ->
      json "internal" serialize_internal deserialize_internal value
        expected_json;
      let out = Result.get_ok (Serde_sexp.to_string serialize_internal value) in
      check "internal sexp" (out = expected_sexp) out;
      let back = Serde_sexp.of_string deserialize_internal out in
      check "internal sexp back" (back = Ok value) (show back))
    cases;
  let nested =
    {| { "next" : { "y": 2, "junk": [{"type":"No"}], "type": "Inline" } ,
         "y" : 1 , "type" : "Inline" } |}
  in
  let expected =
    Ok (Inline { y = 1; next = Some (Inline { y = 2; next = None }) })
  in
  let actual = Serde_yojson.of_string deserialize_internal nested in
  check "tag last" (actual = expected) (show actual);
  let actual =
    Serde_yojson.of_string deserialize_internal
      {|{"id":1,"items":[{"s":"a"},{"s":"b"}],"type":"Strict"}|}
  in
  check "tag last strict" (actual = Ok (Strict strict)) (show actual);
  let actual =
    Serde_sexp.of_string deserialize_internal
      "((y 1) (next (((next ()) (y 2) (type Inline)))) (type Inline))"
  in
  check "tag last sexp" (actual = expected) (show actual);
  for chunk = 1 to 40 do
    let pos = ref 0 in
    let lexbuf =
      Lexing.from_function (fun bytes n ->
          let n = min (min n chunk) (String.length nested - !pos) in
          Bytes.blit_string nested !pos bytes 0 n;
          pos := !pos + n;
          n)
    in
    let actual = Serde_yojson.of_lexbuf deserialize_internal lexbuf in
    check
      (Printf.sprintf "tag last, chunk %d" chunk)
      (actual = expected) (show actual)
  done;
  let items = List.init 5_000 (fun i -> { s = string_of_int i }) in
  let long =
    Result.get_ok
      (Serde_yojson.to_string
         Serde.Ser.(list (s serialize_strict))
         (List.init 3 (fun id -> { id; items })))
  in
  let long =
    String.concat {|],"type":"Strict"}|}
      (Str.split_delim (Str.regexp_string "]}") long)
  in
  let pos = ref 0 in
  let lexbuf =
    Lexing.from_function (fun bytes n ->
        let n = min n (String.length long - !pos) in
        Bytes.blit_string long !pos bytes 0 n;
        pos := !pos + n;
        n)
  in
  let actual =
    Serde_yojson.of_lexbuf (Serde.De.list deserialize_internal) lexbuf
  in
  check "tag after long content"
    (actual = Ok (List.init 3 (fun id -> Strict { id; items })))
    (show actual);
  List.iter
    (fun input ->
      rejects ("internal " ^ input) (fun () ->
          Serde_yojson.of_string deserialize_internal input))
    [
      "{}";
      {|{"y":1}|};
      {|{"type":"Q"}|};
      {|{"type":1}|};
      {|{"y":1|};
      "[]";
      {|"Nothing"|};
      {|{"type":"Strict","id":1,"items":[],"extra":1}|};
      {|{"type":"Inline"}|};
      {|{"y":1 "type":"Inline"}|};
    ];
  rejects "internal around a list" (fun () ->
      Serde_yojson.to_string serialize_bad_internal (Bad [ U ]))

let () =
  json "polymorphic"
    Serde.Ser.(list (s serialize_verdict))
    Serde.De.(list deserialize_verdict)
    [ `Comment; `Request_changes; `LGTM ]
    {|["comment","request_changes","ok"]|};
  List.iter
    (fun (value, expected) ->
      json "action" serialize_action deserialize_action value expected)
    [
      ( `Set_state { state = `Comment; body = None },
        {|{"kind":"set-state","state":"comment"}|} );
      ( `Set_state { state = `LGTM; body = Some "b" },
        {|{"kind":"set-state","state":"ok","body":"b"}|} );
      (`Reply { note = None; kept = None }, {|{"kind":"respond","kept":null}|});
    ];
  json "renamed constructors"
    Serde.Ser.(list (s serialize_renamed))
    Serde.De.(list deserialize_renamed)
    [ NextFile; Rec_ord { some_field = 1 } ]
    {|["nextFile",{"recOrd":{"some_field":1}}]|};
  let action = `Set_state { state = `LGTM; body = None } in
  let out = Result.get_ok (Serde_sexp.to_string serialize_action action) in
  check "action sexp" (out = "((kind set-state) (state ok))") out;
  check "action sexp back"
    (Serde_sexp.of_string deserialize_action out = Ok action)
    out;
  rejects "original name" (fun () ->
      Serde_yojson.of_string deserialize_verdict {|"Request_changes"|})

let () =
  ignore Signature.(serialize_t, deserialize_t, serialize_box, deserialize_box);
  if !failures > 0 then exit 1 else print_endline "formats_test: all passed"
