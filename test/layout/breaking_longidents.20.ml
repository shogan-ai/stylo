type t = Foooooo.Bar.baz
type t = Foooooo.Bar.baaaaaaz
type t = Foooooo.Baaaaaaaaaaaaar.baaaaaaz

(* now, functor apps *)

type t = Foooooo(Bar).baz
type t = Foooooo(Bar).baaaaaaz
type t = Foooooo(Baaaaaaaaaaaaar).baaaaaaz
