let _ = (f x (* c *))
let _ = [ a; b (* c *) ]
let _ = [| a; b (* c *) |]
let _ = { a = 1; b = 2 (* c *) }
let _ = {< x = 1 (* c *) >}
let _ = M.(x (* c *))
let _ = M.[ x (* c *) ]
let _ = M.{ x = 1 (* c *) }
let _ = [%e x (* c *)]
let _ = [%e (* c *)]
let _ = x [@attr y (* c *)]
let _ = x [@attr (* c *)]
let x = 1 [@@attr y (* c *)]
[@@@attr y (* c *)]
type t = [ `A (* c *) ]
type t = [< `A | `B (* c *) ]
type t = [> `A (* c *) ]
type t = < m : int (* c *) >
let _ = (a, b (* c *))
let _ = f x (* c *); g y
type t = F(X (* c *)).t
let _ = ( (* c *) )
let _ = [ (* c *) ]
let f ( (* c *) ) = ()
type t = (int (* c *))
type t = #(int * string (* c *))
type t = (module S (* c *))
type t = int as ('a : value (* c *))
let _ = #( (* c *) )
let #( (* c *) ) = x
let #(a, b (* c *)) = x
let _ = #(a, b (* c *))
let (x (* c *)) = y
let (x : int (* c *)) = y
let (module M (* c *)) = x
let (module M : S (* c *)) = x
let f (C (type a (* c *)) x) = x
let _ = if c then (x (* c *)) else (y (* d *))
let _ = (module M (* c *))
let _ = (module M : S (* c *))
let _ = (e : t (* c *))
let _ = (e :> t (* c *))
let _ = (e (* c *))
let _ = f ~f:(fun x -> x (* c *))
let f (x : int (* c *)) = x
let f ~(x : int (* c *)) = x
let f (type a (* c *)) = x
let f (type a b (* c *)) = x
let f (type (a : value) (* c *)) = x
let f (type (a : value (* c *))) = x
class type c = object ('a (* c *)) end
class c = (d : ct (* c *))
class c = (d (* c *))
class ['a (* c *)] c = object end
module type S = (S (* c *))
module F (X : S (* c *)) = X
module M = F ( (* c *) )
module M = F (struct end (* c *))
module M = (N : S (* c *))
module M = (val x : S (* c *))
module M = (N (* c *))
let (x @ local (* c *)) = y
module (M @ portable (* c *)) = N
type t : (value (* c *))
let _ = ( + (* c *) )
val f : ('a : value (* c *)). 'a -> 'a
val f : (repr_ 'a (* c *)). 'a -> 'a
class type c = ['a (* c *)] d
let _ = x.(i (* c *))
let _ = x.%{i (* c *)}
let _ = { r with a = 1 (* c *) }
let _ = #{ a = 1 (* c *) }
let #{ a (* c *) } = x
let { a (* c *) } = x
let _ = [ x for x in l (* c *) ]
let _ = [: x (* c *) :]
let _ = (.idx_imm(x (* c *)))
let _ = (.idx_mut(x).#foo (* c *))
#syntax quotations on
let _ = <[ x (* c *) ]>
type t = <[ int (* c *) ]>
let _ = <[ f x (* c *) ]>
#syntax quotations off
