(* Constraints *)

let x : some_type_aaaaaaaaaaaaaaaaaaaa -> some_type_bbbbbbbbbbbbbbbbbbb -> cccc = foo

let x : (some_type_aaaaaaaaaaaaaaaaaaaa, some_type_bbbbbbbbbbbbbbbbbbb, cccccc) Hashtbl.t = foo

let x : [ `ascii | `html | `ansi | `unrefined of [ `ansi | `html ] ] = foo

let x : (* a comment *) some_type_aaaaaaaaaaaaaaaaaaaa -> some_type_bbbbbbb = foo

let x : 'a 'b. 'a some_type_aaaaaaaaaaaaaaaaaaaa -> 'b some_type_bbbbbbbbbbbb = foo

let x : type a b. a some_type_aaaaaaaaaaaaaaaaaaaa -> b some_type_bbbbbbbbbbbb = foo

(* Coercions *)

let x :> some_type_aaaaaaaaaaaaaaaaaaaa -> some_type_bbbbbbbbbbbbbbbbbbb -> cccc = foo

let x : some_type_aaaaaaaaaaaaaaaaaaaa :> [ `ascii | `html | `ansi | `unrefined of [ `ansi | `html ] ] = foo

let x : some_type_aaaaaaa :> some_type_b = foo
