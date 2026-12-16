(* Tokens that can break before the record *)

let f = function
  | item :: { pstr_desc = Pstr_eval _; _ } :: items -> ()

let f = function
  | item :: ({ pstr_desc = Pstr_eval _; _ } :: _ as items) -> ()

let f = function
  | x :: ({ Range_info.range_type = `Former_replace _; hunk_index = _ }, Next (next, None)) -> ()

(* Nothing can break before the record *)

let f = function
  | ({ Range_info.range_type = `Former_replace _; hunk_index }, Prev (prev, None)) :: tl -> ()

let f = function
  | Insert_before_comment { after_non_spaced_break = true } -> ()
