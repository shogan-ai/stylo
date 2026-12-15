(* The [.] of a refutation case must not be merged with the token that follows
   it: [.|], [.>], [.:], etc. are operators.

   This covers all the tokens which can come after a refutation case. *)

(* Other cases *)
let x = function _ -> . | _ -> .
let x = match y with _ -> . | _ -> 1
let x = try y with _ -> . | _ -> 1

(* Closing delimiters *)
let x = (function _ -> .)
let x = (((function _ -> .)))
let x = begin function _ -> . end
let x = [ function _ -> . ]
let x = [| function _ -> . |]
let x = [: function _ -> . :]
let x = { l = function _ -> . }
let x = #{ l = function _ -> . }
let x = {< l = function _ -> . >}
let x = #(1, function _ -> .)
let x = M.(function _ -> .)
let x = M.[ function _ -> . ]
let x = M.[| function _ -> . |]
let x = M.{ l = function _ -> . }
let x = M.{< l = function _ -> . >}
let x = y.(function _ -> .)
let x = y.[function _ -> .]
let x = y.{function _ -> .}
let x = y.:(function _ -> .)
let x = y.%(function _ -> .)
let x = y.%[function _ -> .]
let x = y.%{function _ -> .}
let x ?(y = function _ -> .) () = 1

(* Extensions and attributes *)
let x = [%e function _ -> .]
let x = [%e? y when function _ -> .]
let x = 1 [@a function _ -> .]
let x = 1 [@@a function _ -> .]
[@@@a function _ -> .]
[%%e function _ -> .]
let x = (function _ -> .) [@a]
let x = function _ -> . [@@a]

(* Separators *)
let x = [ function _ -> .; function _ -> . ]
let x = [| function _ -> .; function _ -> . |]
let x = [: function _ -> .; function _ -> . :]
let x = { l = function _ -> .; m = 1 }
let x = #{ l = function _ -> .; m = 1 }
let x = {< l = function _ -> .; m = 1 >}
let x = y.%[function _ -> .; function _ -> .]
let x = function _ -> ., 1
let x = (function _ -> ., 1)
let x = #(function _ -> ., 1)

(* Type constraints *)
let x = (function _ -> . : t)
let x = (function _ -> . :> t)
let x = (function _ -> . : t :> u)
let x = (function _ -> . : t @ local)

(* After a closing parenthesis *)
let x = (function _ -> .) y
let x = (function _ -> .).l
let x = (function _ -> .)#m
let x = (function _ -> .)##m
let x = (function _ -> .) |> f

(* Infix operators and attributes, only possible when the [function] is itself at the
   end of some other construction. *)
let x = fun _ -> function _ -> . != y
let x = fun _ -> function _ -> . $ y
let x = fun _ -> function _ -> . % y
let x = fun _ -> function _ -> . & y
let x = fun _ -> function _ -> . && y
let x = fun _ -> function _ -> . * y
let x = fun _ -> function _ -> . ** y
let x = fun _ -> function _ -> . + y
let x = fun _ -> function _ -> . - y
let x = fun _ -> function _ -> . +. y
let x = fun _ -> function _ -> . -. y
let x = fun _ -> function _ -> . +! y
let x = fun _ -> function _ -> . / y
let x = fun _ -> function _ -> . := y
let x = fun _ -> function _ -> . :: y
let x = fun _ -> function _ -> . = y
let x = fun _ -> function _ -> . < y
let x = fun _ -> function _ -> . > y
let x = fun _ -> function _ -> . @ y
let x = fun _ -> function _ -> . @@ y
let x = fun _ -> function _ -> . ^ y
let x = fun _ -> function _ -> . |> y
let x = fun _ -> function _ -> . || y
let x = fun _ -> function _ -> . |+ y
let x = fun _ -> function _ -> . or y
let x = fun _ -> function _ -> . mod y
let x = fun _ -> function _ -> . land y
let x = exclave_ function _ -> . |> y
let x = let y = 1 in function _ -> . |> y
let x = y |> function _ -> . |> y
let x = y :: function _ -> . |> y
let x = y := function _ -> . |> y
let x = - function _ -> . |> y
let x = match y with _ -> function _ -> . |> y
let x = fun y -> function _ -> . |> y
let x = if y then 1 else function _ -> . |> y
let x = try y with _ -> function _ -> . |> y
let x = y.l <- function _ -> . |> y
let x = let open M in function _ -> . |> y
let x = let module M = N in function _ -> . |> y
let x = overwrite_ y with function _ -> . |> y
let x = fun _ -> function _ -> . [@a]
let x = (fun _ -> function _ -> . [@a])

(* Keywords *)
let x = match function _ -> . with _ -> 1
let x = try function _ -> . with _ -> 1
let x = if function _ -> . then 1 else 2
let x = if y then function _ -> . else 2
let x = for i = function _ -> . to 2 do () done
let x = for i = function _ -> . downto 2 do () done
let x = for i = 1 to function _ -> . do () done
let x = while function _ -> . do () done
let x = while y do function _ -> . done
let x = let y = function _ -> . in y
let x = let y = function _ -> . and z = 1 in y
let x = let* y = function _ -> . and* z = 1 in y
let x = [ function _ -> . for y = 1 to 2 ]
let x = [ 1 for y in function _ -> . ]
let x = [ 1 for y in function _ -> . when z ]
let x = [| function _ -> . for y in z |]
let x = [| 1 for y in function _ -> . |]
let x = [: function _ -> . for y in z :]
let x = [: 1 for y in function _ -> . :]

(* Comments *)
let x = function _ -> . (* c *) | _ -> . (* d *)
let x = (function _ -> . (* c *))
let x = [| function _ -> . (* c *) |]
let x = {< l = function _ -> . (* c *) >}
let x = (function _ -> . (* c *) : t)

(* Class fields *)
class c = object
  val x = function _ -> .
  val y = function _ -> .
  method m = function _ -> .
  inherit d
  val z = function _ -> .
  initializer function _ -> .
  constraint 'a = 'b
  val t = function _ -> .
  [@@@a]
  val u = function _ -> .
  [%%e]
  val v = function _ -> .
end

class c = let x = function _ -> . in d

(* Structure items *)
module M = struct let x = function _ -> . end
let x = function _ -> . and y = 1
let x = function _ -> .;;
let x = function _ -> .
type t
let x = function _ -> .
module M = N
let x = function _ -> .
module type S
let x = function _ -> .
open M
let x = function _ -> .
include M
let x = function _ -> .
exception E
let x = function _ -> .
external f : t = "a"
let x = function _ -> .
class c = d
let x = function _ -> .
[@@@a]
let x = function _ -> .
[%%e]
let x = function _ -> .
{%%e|s|}

(* Quotations *)
#syntax quotations on
let x = <[ function _ -> . ]>
let x = <[ (function _ -> . : t) ]>

(* End of file *)
let x = function _ -> .
