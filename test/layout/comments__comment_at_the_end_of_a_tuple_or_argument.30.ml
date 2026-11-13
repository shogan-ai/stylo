let _ = (a, b (* c *))
let _ = (a, bbbbbbbbbbbbbbbbbbbbbbbbb (* c *))
let _ = #(a, bbbbbbbbbbbbbbbbbbbbbbb (* c *))
let (a, bbbbbbbbbbbbbbbbbbbbbbbbb (* c *)) = x
let _ = f (a, b (* c *)) [@attr]
let f ~(x : int (* c *)) = x
let f ~(xxxxxxxxxxxx : iiiiiiiiiint (* c *)) = x
