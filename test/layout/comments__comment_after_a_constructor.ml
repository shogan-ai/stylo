type t =
  | A of int
  | B of string (* a comment which is long enough that it doesn't fit after the constructor *)

type t =
  | A of int
  | B : string -> t (* a comment which is long enough that it doesn't fit after the constructor *)

type t =
  | A of int
  | B of string (* a comment which is long enough that it doesn't fit after the constructor *)
  | C of float
