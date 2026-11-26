let _ = f aaaaaaaaaaaaaaaaaaaaaaaaaa; g y
let _ = f aaaaaaaaaaaaaaaaaaaaaaaaaaa; g y
let _ = f aaaaaaaaaaaaaaaaaa (* c *); g y
let _ = f aaaaaaaaaaaaaaaaaaa (* c *); g y
let _ = (f aaaaaaaaaaaaaaaaaaaaaaaaa; g y)
let _ = (f aaaaaaaaaaaaaaaaaaaaaaaaaa; g y)
let _ = (f aaaaaaaaaaaaaaaaa (* c *); g y)
let _ = (f aaaaaaaaaaaaaaaaaa (* c *); g y)
let _ = x.(aaaaaaaaaaaaaaaaaa (* c *); b)
let _ = x.(aaaaaaaaaaaaaaaaaaa (* c *); b)
let _ = (f aaaaaaaaaaaaaaaa;)
let _ = (f aaaaaaaaaaaaaaaaa;)
let _ = (f aaaaaaaaaaaaaaaaaaaaaa;)
let _ = (f aaaaaaaaaaaaaaaaaaaaaaa;)
let _ = (f aaaaaaa (* c *);)
let _ = (f aaaaaaaa (* c *);)
let _ = (f aaaaaaaaaaaaa (* c *);)
let _ = (f aaaaaaaaaaaaaa (* c *);)
type t = < m : aaaaaa; n : int >
type t = < m : aaaaaaa; n : int >
type t = < m : aaaaaaaaaaaaa; n : int >
type t = < m : aaaaaaaaaaaaaa; n : int >
type t = < m : aaaa (* c *); n : int >
type t = < m : aaaaa (* c *); n : int >
type t = < m : aaaaaaaaaaaaaaa (* c *); n : int >
type t = < m : aaaaaaaaaaaaaaaa (* c *); n : int >
type t = < m : int; n : aaaaa; >
type t = < m : int; n : aaaaaa; >
type t = < m : int; n : aaaaaaaaaaaa; >
type t = < m : int; n : aaaaaaaaaaaaa; >
type t = < m : int; n : aaa (* c *); >
type t = < m : int; n : aaaa (* c *); >
type t = < m : int; n : aaaaaaaaaaaaaaa (* c *); >
type t = < m : int; n : aaaaaaaaaaaaaaaa (* c *); >
let _ = {< x = aaaaa; y = 2 >}
let _ = {< x = aaaaaa; y = 2 >}
let _ = {< x = aaaaaaaaaaa; y = 2 >}
let _ = {< x = aaaaaaaaaaaa; y = 2 >}
let _ = {< x = aa (* c *); y = 2 >}
let _ = {< x = aaa (* c *); y = 2 >}
let _ = {< x = aaaaaaaaaaaaaaaaaa (* c *); y = 2 >}
let _ = {< x = aaaaaaaaaaaaaaaaaaa (* c *); y = 2 >}
let _ = {< x = 1; y = aaaa; >}
let _ = {< x = 1; y = aaaaa; >}
let _ = {< x = 1; y = aaaaaaaaaa; >}
let _ = {< x = 1; y = aaaaaaaaaaa; >}
let _ = {< x = 1; y = a (* c *); >}
let _ = {< x = 1; y = aa (* c *); >}
let _ = {< x = 1; y = aaaaaaaaaaaaaaaaaa (* c *); >}
let _ = {< x = 1; y = aaaaaaaaaaaaaaaaaaa (* c *); >}
let _ = x.%{aaaaaaaaaaaaaa; b}
let _ = x.%{aaaaaaaaaaaaaaa; b}
let _ = x.%{aaaaaaaaaaaaaaaaaaaa; b}
let _ = x.%{aaaaaaaaaaaaaaaaaaaaa; b}
let _ = x.%{aaaaa (* c *); b}
let _ = x.%{aaaaaa (* c *); b}
let _ = x.%{aaaaaaaaaaa (* c *); b}
let _ = x.%{aaaaaaaaaaaa (* c *); b}
let _ = x.%{a; baaaaaaaaaaaa;}
let _ = x.%{a; baaaaaaaaaaaaa;}
let _ = x.%{a; baaaaaaaaaaaaaaaaaa;}
let _ = x.%{a; baaaaaaaaaaaaaaaaaaa;}
let _ = x.%{a; baaa (* c *);}
let _ = x.%{a; baaaa (* c *);}
let _ = x.%{a; baaaaaaaaa (* c *);}
let _ = x.%{a; baaaaaaaaaa (* c *);}
