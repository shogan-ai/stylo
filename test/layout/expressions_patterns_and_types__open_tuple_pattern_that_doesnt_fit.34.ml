let f = function
  | (~aaaaaaaaaaaaaaa, ~bbbbbbbbbbbbbbbbbbb, ..) -> 1

let f = function
  | ~aaaaaaaaaaaaaaa, ~bbbbbbbbbbbbbbbbbbb, .. -> 1

let f = function
  | Some (~aaaaaaaaaaaaaaa, ~bbbbbbbbbbbbbbbbbbb, ..) -> 1

let f = function
  | #(~aaaaaaaaaaaaaaa, ~bbbbbbbbbbbbbbbbbbb, ..) -> 1

(* Nothing to split when it fits. *)
let f = function
  | (~aaaaaa, ~bbbbbb, ..) -> 1

let f = function
  | #(~aaaaaa, ~bbbbbb, ..) -> 1
