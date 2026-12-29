open Sexplib.Std

type s = { s : string } [@@deriving serialize, deserialize, sexp]
type f = { f : float } [@@deriving serialize, deserialize, sexp]

type prims = { b : bool; c : char; u : unit; i32 : int32; i64 : int64 }
[@@deriving serialize, deserialize, sexp]

type o = { a : int; o : int option } [@@deriving serialize, deserialize, sexp]
type l = { x : s list } [@@deriving serialize, deserialize, sexp]

type v = U | N of int | T of int * string | R of { a : int; b : string }
[@@deriving serialize, deserialize, sexp]

type vs = v list [@@deriving serialize, deserialize, sexp]
type tree = Leaf | Node of tree list [@@deriving serialize, deserialize, sexp]

type even = Zero | Even of odd
and odd = { pred : even } [@@deriving serialize, deserialize, sexp]

type 'a box = { v : 'a } [@@deriving serialize, deserialize, sexp]

type ('a, 'b) either = Left of 'a | Right of 'b
[@@deriving serialize, deserialize, sexp]

type 'a chain = End | Link of 'a * 'a chain
[@@deriving serialize, deserialize, sexp]

type 'a nested = Flat of 'a | Deep of 'a list nested
[@@deriving serialize, deserialize, sexp]

type boxes = { ints : int box; strings : string box list }
[@@deriving serialize, deserialize, sexp]

type tuples = { pair : int * string; triples : (int * int * bool) list }
[@@deriving serialize, deserialize, sexp]

type shadowing = {
  string : string;
  int : int;
  list : int list;
  ctx : bool;
  invalid_tag : string;
}
[@@deriving serialize, deserialize, sexp]

[@@@warning "-30"]

type same_a = { same : int }
and same_b = { same : string } [@@deriving serialize, deserialize]

type documented = {
  field : int; [@serde { rename = "renamed" }]  (** documented *)
  other : int; [@serde { default = 7 }]
}
[@@deriving serialize, deserialize]

type tagged = Unit | One of int | Two of int * s | Rec of { x : int }
[@@deriving serialize, deserialize] [@@serde { tag = "t"; content = "c" }]

type strict = { id : int; items : s list }
[@@deriving serialize, deserialize] [@@serde { deny_unknown_fields = true }]

type internal =
  | Nothing
  | Strict of strict
  | Boxed of int box
  | Inline of { y : int; next : internal option }
[@@deriving serialize, deserialize] [@@serde { tag = "type" }]

type bad_internal = Bad of vs
[@@deriving serialize, deserialize] [@@serde { tag = "type" }]

type verdict = [ `Comment | `Request_changes | `LGTM [@serde { rename = "ok" }] ]
[@@deriving serialize, deserialize] [@@serde { rename_all = "snake_case" }]

type action =
  [ `Set_state of patch | `Reply of reply [@serde { rename = "respond" }] ]
[@@deriving serialize, deserialize]
[@@serde { tag = "kind"; rename_all = "kebab-case" }]

and patch = { state : verdict; body : string option }
[@@deriving serialize, deserialize] [@@serde { skip_none = true }]

and reply = {
  note : string option; [@serde { skip_none = true }]
  kept : string option;
}
[@@deriving serialize, deserialize]

type renamed = NextFile | Rec_ord of { some_field : int }
[@@deriving serialize, deserialize] [@@serde { rename_all = "camelCase" }]
