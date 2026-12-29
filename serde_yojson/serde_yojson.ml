open Serde

let ( let* ) = Result.bind

module Serializer = struct
  type output = unit
  type state = { buf : Buffer.t; mutable first : bool }

  let nest state = state

  let write_char { buf; _ } char =
    Buffer.add_char buf char;
    Ok ()

  let write_key state name =
    Yojson.Safe.write_string state.buf name;
    write_char state ':'

  let separate state =
    if state.first then state.first <- false else Buffer.add_char state.buf ','

  let container self state opening closing contents =
    Buffer.add_char state.buf opening;
    state.first <- true;
    let* () = Ser.serialize self contents in
    state.first <- false;
    write_char state closing

  let tagged state name payload =
    Buffer.add_char state.buf '{';
    let* () = write_key state name in
    let* () = payload () in
    write_char state '}'

  let serialize_bool _self { buf; _ } bool =
    Ok (Yojson.Safe.write_bool buf bool)

  let serialize_string _self { buf; _ } string =
    Ok (Yojson.Safe.write_string buf string)

  let serialize_int31 _self { buf; _ } int = Ok (Yojson.Safe.write_int buf int)
  let serialize_int16 = serialize_int31

  let serialize_int8 self state char =
    serialize_int31 self state (Char.code char)

  let serialize_int32 _self { buf; _ } int =
    Ok (Buffer.add_string buf (Int32.to_string int))

  let serialize_int64 _self { buf; _ } int =
    Ok (Buffer.add_string buf (Int64.to_string int))

  let serialize_float _self { buf; _ } float =
    if Float.is_finite float then Ok (Yojson.Safe.write_float buf float)
    else Error (`Msg "JSON cannot represent nan or infinity")

  let serialize_none _self { buf; _ } = Ok (Yojson.Safe.write_null buf ())
  let serialize_some self _state value = Ser.serialize self value

  let serialize_sequence self state ~size:_ elements =
    container self state '[' ']' elements

  let serialize_element self state element =
    separate state;
    Ser.serialize self element

  let serialize_record self state ~rec_type:_ ~size:_ fields =
    container self state '{' '}' fields

  let serialize_field self state ~name value =
    separate state;
    let* () = write_key state name in
    Ser.serialize self value

  let serialize_unit_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name =
    serialize_string self state cstr_name

  let serialize_newtype_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name
      value =
    tagged state cstr_name (fun () -> Ser.serialize self value)

  let serialize_tuple_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name
      ~size:_ elements =
    tagged state cstr_name (fun () -> container self state '[' ']' elements)

  let serialize_record_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name
      ~size:_ fields =
    tagged state cstr_name (fun () -> container self state '{' '}' fields)
end

module Deserializer = struct
  type state = {
    lexer : Yojson.lexer_state;
    lexbuf : Lexing.lexbuf;
    pin : int ref;
    mutable first : bool;
    mutable has_payload : bool;
  }

  let unpinned = max_int

  let refill_from_pin refill pin lexbuf =
    let open Lexing in
    let start = lexbuf.lex_start_pos in
    let pinned = Int.min start (!pin - lexbuf.lex_abs_pos) in
    let abs = lexbuf.lex_abs_pos in
    lexbuf.lex_start_pos <- pinned;
    refill lexbuf;
    lexbuf.lex_start_pos <- start - (lexbuf.lex_abs_pos - abs)

  let make (lexbuf : Lexing.lexbuf) =
    let pin = ref unpinned in
    let refill_buff = refill_from_pin lexbuf.refill_buff pin in
    {
      lexer = Yojson.init_lexer ();
      lexbuf = { lexbuf with refill_buff };
      pin;
      first = true;
      has_payload = false;
    }

  let nest state = state

  let error { lexbuf; _ } fmt =
    let offset = lexbuf.lex_abs_pos + lexbuf.lex_curr_pos in
    Printf.ksprintf
      (fun msg -> Error (`Msg (Printf.sprintf "%s at byte %d" msg offset)))
      fmt

  let read fn { lexer; lexbuf; _ } =
    match fn lexer lexbuf with
    | value -> Ok value
    | exception Yojson.Json_error msg -> Error (`Msg msg)

  let eof = '\000'

  let rec peek_raw lexbuf =
    if lexbuf.Lexing.lex_curr_pos < lexbuf.lex_buffer_len then
      Bytes.get lexbuf.lex_buffer lexbuf.lex_curr_pos
    else if lexbuf.lex_eof_reached then eof
    else (
      lexbuf.lex_start_pos <- lexbuf.lex_curr_pos;
      lexbuf.refill_buff lexbuf;
      peek_raw lexbuf)

  let peek { lexer; lexbuf; _ } =
    match peek_raw lexbuf with
    | ' ' | '\t' | '\r' | '\n' | '/' -> (
        match Yojson.Safe.read_space lexer lexbuf with
        | () -> peek_raw lexbuf
        | exception Yojson.Json_error _ -> peek_raw lexbuf)
    | char -> char

  let advance { lexbuf; _ } = lexbuf.lex_curr_pos <- lexbuf.lex_curr_pos + 1

  let at_end { lexbuf; _ } =
    lexbuf.lex_eof_reached && lexbuf.lex_curr_pos >= lexbuf.lex_buffer_len

  let unexpected state expected =
    let char = peek state in
    if at_end state then
      error state "expected %s but reached the end of input" expected
    else error state "expected %s but found %C" expected char

  let expect state char =
    if peek state = char then Ok (advance state)
    else unexpected state (Printf.sprintf "%C" char)

  let finish state =
    ignore (peek state);
    if at_end state then Ok () else unexpected state "end of input"

  let scalar fn state =
    ignore (peek state);
    read fn state

  let deserialize_string _self state = scalar Yojson.Safe.read_string state
  let deserialize_int31 _self state = scalar Yojson.Safe.read_int state
  let deserialize_int32 _self state = scalar Yojson.Safe.read_int32 state
  let deserialize_int64 _self state = scalar Yojson.Safe.read_int64 state
  let deserialize_bool _self state = scalar Yojson.Safe.read_bool state
  let deserialize_float _self state = scalar Yojson.Safe.read_number state

  let ranged self state ~min ~max =
    let* int = deserialize_int31 self state in
    if int >= min && int <= max then Ok int
    else error state "integer %d is out of range" int

  let deserialize_int8 self state =
    let* int = ranged self state ~min:0 ~max:255 in
    Ok (Char.chr int)

  let deserialize_int16 self state = ranged self state ~min:(-32768) ~max:32767

  let deserialize_option self state de =
    if peek state = 'n' then
      let* () = read Yojson.Safe.read_null state in
      Ok None
    else
      match De.deserialize self de with
      | Ok value -> Ok (Some value)
      | Error err -> Error err

  let deserialize_identifier self state visitor =
    let* str = deserialize_string self state in
    Visitor.visit_string self visitor str

  let container self state opening closing de =
    match expect state opening with
    | Error err -> Error err
    | Ok () -> (
        state.first <- true;
        match De.deserialize self de with
        | Error _ as err -> err
        | Ok _ as value -> (
            match expect state closing with
            | Error err -> Error err
            | Ok () ->
                state.first <- false;
                value))

  let separate state =
    if state.first then Ok (state.first <- false) else expect state ','

  let deserialize_sequence self state ~size de =
    container self state '[' ']' (de ~size)

  let deserialize_element self state de =
    if peek state = ']' then Ok None
    else
      match separate state with
      | Error err -> Error err
      | Ok () -> (
          match De.deserialize self de with
          | Ok value -> Ok (Some value)
          | Error err -> Error err)

  let deserialize_record self state ~name:_ ~size:_ de =
    container self state '{' '}' de

  let deserialize_key self state visitor =
    if peek state = '}' then Ok None
    else
      match separate state with
      | Error err -> Error err
      | Ok () -> (
          match deserialize_string self state with
          | Error err -> Error err
          | Ok str -> (
              match expect state ':' with
              | Error err -> Error err
              | Ok () -> (
                  match Visitor.visit_string self visitor str with
                  | Ok key -> Ok (Some key)
                  | Error err -> Error err)))

  let deserialize_field self _state ~name:_ de = De.deserialize self de
  let deserialize_ignored_any _self state = scalar Yojson.Safe.skip_json state

  let lookahead ({ lexer; lexbuf; pin; _ } as state) fn =
    let position = lexbuf.lex_abs_pos + lexbuf.lex_curr_pos in
    let outer_pin = !pin and line = lexer.lnum and bol = lexer.bol in
    pin := Int.min outer_pin position;
    let result = fn state in
    lexbuf.lex_curr_pos <- position - lexbuf.lex_abs_pos;
    lexer.lnum <- line;
    lexer.bol <- bol;
    pin := outer_pin;
    result

  let deserialize_tag _self state ~tag =
    let rec find state =
      let* key = scalar Yojson.Safe.read_string state in
      let* () = expect state ':' in
      if String.equal key tag then scalar Yojson.Safe.read_string state
      else
        let* () = scalar Yojson.Safe.skip_json state in
        if peek state = '}' then missing ()
        else
          let* () = expect state ',' in
          find state
    and missing () = Error (`Msg (Printf.sprintf "missing field %S" tag)) in
    lookahead state (fun state ->
        let* () = expect state '{' in
        if peek state = '}' then missing () else find state)

  let deserialize_variant self state de ~name:_ ~variants:_ =
    match peek state with
    | '"' ->
        state.has_payload <- false;
        De.deserialize self de
    | '{' ->
        advance state;
        state.has_payload <- true;
        let* value = De.deserialize self de in
        let* () = expect state '}' in
        Ok value
    | _ -> unexpected state "a variant"

  let payload state =
    if state.has_payload then expect state ':'
    else error state "expected a constructor with arguments"

  let deserialize_unit_variant _self state =
    if state.has_payload then
      let* () = expect state ':' in
      scalar Yojson.Safe.read_null state
    else Ok ()

  let deserialize_newtype_variant self state de =
    let* () = payload state in
    De.deserialize self de

  let deserialize_tuple_variant self state ~size de =
    let* () = payload state in
    deserialize_sequence self state ~size de

  let deserialize_record_variant self state ~size de =
    let* () = payload state in
    container self state '{' '}' (de ~size)
end

let to_buffer buf ser value =
  Serde.serialize (module Serializer) { Serializer.buf; first = true } ser value

let to_string ser value =
  let buf = Buffer.create 256 in
  let* () = to_buffer buf ser value in
  Ok (Buffer.contents buf)

let of_lexbuf de lexbuf =
  let state = Deserializer.make lexbuf in
  let* value = Serde.deserialize (module Deserializer) state de in
  let* () = Deserializer.finish state in
  Ok value

let of_string de string = of_lexbuf de (Lexing.from_string string)
let of_channel de channel = of_lexbuf de (Lexing.from_channel channel)
