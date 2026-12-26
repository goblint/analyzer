type t = Q.t = {
  num: Z.t;
  den: Z.t;
}
[@@deriving hash]

let pretty () x = GoblintCil.Pretty.text (Q.to_string x)
