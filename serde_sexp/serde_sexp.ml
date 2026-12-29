open Serde

let ( let* ) = Result.bind

module Serializer = struct
  type output = unit
  type state = { buf : Buffer.t; mutable first : bool }

  let nest state = state

  let write_atom { buf; _ } atom =
    Buffer.add_string buf (Sexplib0.Sexp.to_string (Atom atom))

  let atom state atom = Ok (write_atom state atom)

  let separate state =
    if state.first then state.first <- false else Buffer.add_char state.buf ' '

  let close state =
    state.first <- false;
    Ok (Buffer.add_char state.buf ')')

  let list self state contents =
    Buffer.add_char state.buf '(';
    state.first <- true;
    let* () = Ser.serialize self contents in
    close state

  let tagged self state name contents =
    Buffer.add_char state.buf '(';
    write_atom state name;
    state.first <- false;
    let* () = Ser.serialize self contents in
    close state

  let serialize_bool _self state bool = atom state (Bool.to_string bool)
  let serialize_string _self state string = atom state string
  let serialize_int31 _self state int = atom state (Int.to_string int)
  let serialize_int16 = serialize_int31

  let serialize_int8 self state char =
    serialize_int31 self state (Char.code char)

  let serialize_int32 _self state int = atom state (Int32.to_string int)
  let serialize_int64 _self state int = atom state (Int64.to_string int)

  let serialize_float _self state float =
    let short = Printf.sprintf "%.15G" float in
    atom state
      (if Float.equal (float_of_string short) float then short
       else Printf.sprintf "%.17G" float)

  let serialize_none _self { buf; _ } = Ok (Buffer.add_string buf "()")
  let serialize_some self state value = list self state value
  let serialize_sequence self state ~size:_ elements = list self state elements

  let serialize_element self state element =
    separate state;
    Ser.serialize self element

  let serialize_record self state ~rec_type:_ ~size:_ fields =
    list self state fields

  let serialize_field self state ~name value =
    separate state;
    Buffer.add_char state.buf '(';
    write_atom state name;
    Buffer.add_char state.buf ' ';
    let* () = Ser.serialize self value in
    close state

  let serialize_unit_variant _self state ~var_type:_ ~cstr_idx:_ ~cstr_name =
    atom state cstr_name

  let serialize_newtype_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name
      value =
    tagged self state cstr_name (fun ctx ->
        separate state;
        value ctx)

  let serialize_tuple_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name
      ~size:_ elements =
    tagged self state cstr_name elements

  let serialize_record_variant self state ~var_type:_ ~cstr_idx:_ ~cstr_name
      ~size:_ fields =
    tagged self state cstr_name fields
end

module Reader = struct
  type t = { src : string; mutable pos : int }

  exception Error of string * int

  let fail t msg = raise (Error (msg, t.pos))
  let is_eof t = t.pos >= String.length t.src
  let looking_at t i char = i < String.length t.src && t.src.[i] = char

  let next t =
    if is_eof t then fail t "unexpected end of input"
    else
      let char = t.src.[t.pos] in
      t.pos <- t.pos + 1;
      char

  let rec skip_block t depth =
    match next t with
    | '|' when looking_at t t.pos '#' ->
        t.pos <- t.pos + 1;
        if depth > 1 then skip_block t (depth - 1)
    | '#' when looking_at t t.pos '|' ->
        t.pos <- t.pos + 1;
        skip_block t (depth + 1)
    | _ -> skip_block t depth

  let digit t base =
    let char = next t in
    let value =
      match char with
      | '0' .. '9' -> Char.code char - 48
      | 'a' .. 'f' -> Char.code char - 87
      | 'A' .. 'F' -> Char.code char - 55
      | _ -> base
    in
    if value < base then value else fail t "invalid escape sequence"

  let escape t buf =
    match next t with
    | 'n' -> Buffer.add_char buf '\n'
    | 't' -> Buffer.add_char buf '\t'
    | 'r' -> Buffer.add_char buf '\r'
    | 'b' -> Buffer.add_char buf '\b'
    | ('\\' | '"' | '\'' | ' ') as char -> Buffer.add_char buf char
    | 'x' ->
        let high = digit t 16 in
        Buffer.add_char buf (Char.chr ((high * 16) + digit t 16))
    | '0' .. '9' ->
        t.pos <- t.pos - 1;
        let a = digit t 10 in
        let b = digit t 10 in
        let code = (a * 100) + (b * 10) + digit t 10 in
        if code > 255 then fail t "invalid escape sequence"
        else Buffer.add_char buf (Char.chr code)
    | '\n' ->
        while looking_at t t.pos ' ' || looking_at t t.pos '\t' do
          t.pos <- t.pos + 1
        done
    | _ -> fail t "invalid escape sequence"

  let quoted t =
    let buf = Buffer.create 16 in
    let rec go () =
      match next t with
      | '"' -> Buffer.contents buf
      | '\\' ->
          escape t buf;
          go ()
      | char ->
          Buffer.add_char buf char;
          go ()
    in
    go ()

  let bare t =
    let start = t.pos in
    let rec go () =
      if not (is_eof t) then
        match t.src.[t.pos] with
        | ' ' | '\t' | '\n' | '\r' | '\012' | '(' | ')' | '"' | ';' -> ()
        | _ ->
            t.pos <- t.pos + 1;
            go ()
    in
    go ();
    String.sub t.src start (t.pos - start)

  let rec peek t =
    if is_eof t then None
    else
      match t.src.[t.pos] with
      | ' ' | '\t' | '\n' | '\r' | '\012' ->
          t.pos <- t.pos + 1;
          peek t
      | ';' ->
          while not (is_eof t || t.src.[t.pos] = '\n') do
            t.pos <- t.pos + 1
          done;
          peek t
      | '#' when looking_at t (t.pos + 1) '|' ->
          t.pos <- t.pos + 2;
          skip_block t 1;
          peek t
      | '#' when looking_at t (t.pos + 1) ';' ->
          t.pos <- t.pos + 2;
          skip t;
          peek t
      | char -> Some char

  and atom t =
    match peek t with
    | None -> fail t "unexpected end of input"
    | Some (('(' | ')') as char) ->
        fail t (Printf.sprintf "expected an atom but found %C" char)
    | Some '"' ->
        t.pos <- t.pos + 1;
        quoted t
    | Some _ -> bare t

  and skip t =
    match peek t with
    | Some '(' ->
        t.pos <- t.pos + 1;
        while peek t <> Some ')' do
          skip t
        done;
        t.pos <- t.pos + 1
    | _ -> ignore (atom t)

  let expect t char =
    match peek t with
    | Some found when found = char -> t.pos <- t.pos + 1
    | Some found ->
        fail t (Printf.sprintf "expected %C but found %C" char found)
    | None -> fail t "unexpected end of input"
end

module Deserializer = struct
  type state = {
    reader : Reader.t;
    mutable in_field : bool;
    mutable has_payload : bool;
  }

  let nest state = state

  let read fn state =
    match fn state.reader with
    | value -> Ok value
    | exception Reader.Error (msg, pos) ->
        Error (`Msg (Printf.sprintf "%s at byte %d" msg pos))

  let expect state char = read (fun reader -> Reader.expect reader char) state

  let scalar name of_string state =
    let* atom = read Reader.atom state in
    match of_string atom with
    | Some value -> Ok value
    | None -> Error (`Msg (Printf.sprintf "expected %s but found %S" name atom))

  let deserialize_string _self state = read Reader.atom state
  let deserialize_bool _self state = scalar "a bool" bool_of_string_opt state
  let deserialize_int31 _self state = scalar "an int" int_of_string_opt state

  let deserialize_int32 _self state =
    scalar "an int32" Int32.of_string_opt state

  let deserialize_int64 _self state =
    scalar "an int64" Int64.of_string_opt state

  let deserialize_float _self state = scalar "a float" float_of_string_opt state

  let ranged ~min ~max atom =
    match int_of_string_opt atom with
    | Some int when int >= min && int <= max -> Some int
    | _ -> None

  let deserialize_int8 _self state =
    let* int = scalar "an int8" (ranged ~min:0 ~max:255) state in
    Ok (Char.chr int)

  let deserialize_int16 _self state =
    scalar "an int16" (ranged ~min:(-32768) ~max:32767) state

  let list self state de =
    let* () = expect state '(' in
    let* value = De.deserialize self de in
    let* () = expect state ')' in
    Ok value

  let deserialize_option self state de =
    let* () = expect state '(' in
    let* next = read Reader.peek state in
    let* value =
      if next = Some ')' then Ok None
      else
        let* value = De.deserialize self de in
        Ok (Some value)
    in
    let* () = expect state ')' in
    Ok value

  let deserialize_identifier self state visitor =
    let* str = deserialize_string self state in
    Visitor.visit_string self visitor str

  let deserialize_sequence self state ~size de = list self state (de ~size)

  let deserialize_element self state de =
    let* next = read Reader.peek state in
    if next = Some ')' then Ok None
    else
      let* value = De.deserialize self de in
      Ok (Some value)

  let close_field state =
    if state.in_field then (
      state.in_field <- false;
      expect state ')')
    else Ok ()

  let fields self state de =
    let outer = state.in_field in
    state.in_field <- false;
    let* value = De.deserialize self de in
    let* () = close_field state in
    state.in_field <- outer;
    Ok value

  let deserialize_record self state ~name:_ ~size:_ de =
    list self state (fun self -> fields self state de)

  let deserialize_key self state visitor =
    let* () = close_field state in
    let* next = read Reader.peek state in
    if next = Some ')' then Ok None
    else
      let* () = expect state '(' in
      state.in_field <- true;
      let* str = deserialize_string self state in
      let* key = Visitor.visit_string self visitor str in
      Ok (Some key)

  let deserialize_field self _state ~name:_ de = De.deserialize self de
  let deserialize_ignored_any _self state = read Reader.skip state

  let find_tag tag reader =
    Reader.expect reader '(';
    let rec find () =
      if Reader.peek reader = Some ')' then
        Reader.fail reader (Printf.sprintf "missing field %S" tag)
      else (
        Reader.expect reader '(';
        if String.equal (Reader.atom reader) tag then Reader.atom reader
        else (
          while Reader.peek reader <> Some ')' do
            Reader.skip reader
          done;
          Reader.expect reader ')';
          find ()))
    in
    find ()

  let deserialize_tag _self state ~tag =
    let position = state.reader.pos in
    let result = read (find_tag tag) state in
    state.reader.pos <- position;
    result

  let deserialize_variant self state de ~name:_ ~variants:_ =
    let* next = read Reader.peek state in
    if next = Some '(' then
      list self state (fun self ->
          state.has_payload <- true;
          De.deserialize self de)
    else (
      state.has_payload <- false;
      De.deserialize self de)

  let payload state =
    if state.has_payload then Ok ()
    else Error (`Msg "expected a constructor with arguments")

  let deserialize_unit_variant _self state =
    if state.has_payload then
      Error (`Msg "expected a constructor without arguments")
    else Ok ()

  let deserialize_newtype_variant self state de =
    let* () = payload state in
    De.deserialize self de

  let deserialize_tuple_variant self state ~size de =
    let* () = payload state in
    De.deserialize self (de ~size)

  let deserialize_record_variant self state ~size de =
    let* () = payload state in
    fields self state (de ~size)
end

let to_buffer buf ser value =
  Serde.serialize (module Serializer) { Serializer.buf; first = true } ser value

let to_string ser value =
  let buf = Buffer.create 256 in
  let* () = to_buffer buf ser value in
  Ok (Buffer.contents buf)

let of_string de src =
  let state =
    {
      Deserializer.reader = { src; pos = 0 };
      in_field = false;
      has_payload = false;
    }
  in
  let* value = Serde.deserialize (module Deserializer) state de in
  let* next = Deserializer.read Reader.peek state in
  match next with
  | None -> Ok value
  | Some char ->
      Error (`Msg (Printf.sprintf "expected end of input but found %C" char))
