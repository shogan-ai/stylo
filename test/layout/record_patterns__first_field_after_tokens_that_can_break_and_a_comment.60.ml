(* Tokens that can break before the record *)

let f = function
  | x :: { (* comment *) range_type = Former_replace; hunk_index = _ } :: _ -> ()

let f = function
  | x :: ({ (* comment *) range_type = Former_replace; hunk_index = _ } :: _ as tl) -> ()

(* Nothing can break before the record *)

let f = function
  | { (* comment *) range_type = Former_replace; hunk_index = Some_index _ } :: _ -> ()
