# serde.ml

A serialization framework for OCaml inspired by
[serde-rs](https://github.com/serde-rs). Forked from the archived
[serde-ml/serde](https://github.com/serde-ml/serde) by Leandro Ostera.

The main goals for `serde.ml` are:

* **Serialization** -- take arbitary data structures from the user and turn
  them into specific formats with maximum efficiency.

* **Deserialization** -- read arbitrary data that you parse into data
  structures of the user's choice with maximum efficiency.

```ocaml
type rank = Captain | Chief_petty_officer [@@deriving serialize, deserialize]
type t = { name : string; rank : rank } [@@deriving serialize, deserialize]

let obrien = { name = "Miles O'Brien"; rank = Chief_petty_officer }
let sisko = { name = "Benjamin Sisko"; rank = Captain }

> Serde_yojson.to_string serialize_t obrien
Ok "{\"name\":\"Miles O'Brien\",\"rank\":\"Chief_petty_officer\"}"

> Serde_yojson.of_string deserialize_t "{\"name\":\"Miles O'Brien\",\"rank\":\"Chief_petty_officer\"}"
Ok {name = "Miles O'Brien"; rank = Chief_petty_officer}

> Serde_sexp.to_string serialize_t obrien
Ok "((name \"Miles O'Brien\") (rank Chief_petty_officer))"

> Serde_sexp.of_string deserialize_t "((name \"Miles O'Brien\") (rank Chief_petty_officer))"
Ok {name = "Miles O'Brien"; rank = Chief_petty_officer}
```

### Installation

```
; opam pin serde git+https://github.com/andyyu-io/ocaml-serde -y
; opam pin serde_derive git+https://github.com/andyyu-io/ocaml-serde -y
; opam pin serde_yojson git+https://github.com/andyyu-io/ocaml-serde -y
; opam pin serde_sexp git+https://github.com/andyyu-io/ocaml-serde -y
```

### Usage

To derive deserialize/serialize functions for your data types, make sure to

* include the `serde` library
* include `(preprocess (pps serde_derive))` in your library config
* include any of the formats you want to use (`serde_yojson` or `serde_sexp`)

Now you can add `@@deriving` annotations to your types:

```ocaml
type rank = Captain | Chief_petty_officer [@@deriving serialize, deserialize]
type t = { name : string; rank : rank } [@@deriving serialize, deserialize]
```

And use them with the formats:

```ocaml
Serde_yojson.to_string serialize_rank { name = "Benjamin Sisko"; rank = Captain }
```

Variants are externally tagged by default. Internal and adjacent tagging are
available too:

```ocaml
type event = Login of { user : string } | Logout
[@@deriving serialize, deserialize] [@@serde { tag = "type" }]
(* {"type":"Login","user":"sisko"} *)

type message = Text of string | Ping
[@@deriving serialize, deserialize] [@@serde { tag = "t"; content = "c" }]
(* {"t":"Text","c":"hello"} *)
```

Use `rename` and `rename_all` to choose the names of fields and constructors,
and `skip_none` to leave out `None` fields:

```ocaml
type verdict = [ `Approve | `Request_changes ]
[@@deriving serialize, deserialize] [@@serde { rename_all = "snake_case" }]

type batch = { verdict : verdict; body : string option }
[@@deriving serialize, deserialize] [@@serde { skip_none = true }]
(* {"verdict":"request_changes"} *)
```

## Contributing

Check the [CONTRIBUTING.md](./CONTRIBUTING.md) for a small guide on how to
implement new data formats.
