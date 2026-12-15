let f = function
  | (* a comment filling line *)
    Aaaaaaaa _ -> 1

let f = function
  | (* a comment filling line *)
    `Aaaaaaa _ -> 1

let f = function
  | (* a comment filling line *)
    lazy aaaaa -> 1

let f = function
  | (* a comment filling line *)
    exception Aaaaa -> 1

let f = function
  | (* a comment filling line *)
    Aaaaaaaa (type a) (x : a) -> 1

let f = function
  | (* a comment filling line *)
    Foo (type a b c) (x, y) -> 1

(* The argument still goes on its own line when it doesn't fit. *)
let f = function
  | (* a comment filling line *)
    Aaaaaaaaaaaaaaaa bbbbbbbbbbbbbbbb -> 1

let f = function
  | (* a comment filling line *)
    Foo (type a b c) (argument1, argument2) -> 1

let f = function
  | Foo (type a b c) (argument1, argument2) -> 1

(* Only the alternative right after the comment is concerned. *)
let f = function
  | (* a comment filling line *)
    Aaaaaaaa _ | Bbbbbbbb _ | Cccccccc _ -> 1

let f = function
  | Aaaaaaaa _
  | (* a comment filling line *)
    Bbbbbbbb _ | Cccccccc _ -> 1

let f = function
  | (* a comment filling line *)
    ((Aaaaaaaa _ | Bbbbbbbb _ | Cccccccc _), _) -> 1

let f = function
  | (* a comment filling line *)
    (Aaaaaaaa _, Bbbbbbbb _, Cccccccc _) -> 1
