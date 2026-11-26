let _ = f x (* c *); g y
let _ = (f x (* c *); g y)
let _ = begin f x (* c *); g y end
let _ = while c do f x (* c *); g y done
let _ = match x with A -> f x (* c *); g y | B -> ()
let _ = x.(a (* c *); b)
let _ = (f x (* c *);)
let _ = (f x; g y (* c *);)
type t = < m : int (* c *); n : int >
type t = < m : int; n : int (* c *); >
let _ = {< x = 1 (* c *); y = 2 >}
let _ = {< x = 1; y = 2 (* c *); >}
let _ = x.%{a (* c *); b}
let _ = x.%{a; b (* c *);}
let _ = x.M.%[a (* c *); b]
