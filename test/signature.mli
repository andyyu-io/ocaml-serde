type t = { name : string } [@@deriving serialize, deserialize]
type 'a box = Box of 'a [@@deriving serialize, deserialize]
