(* below the limit *)
let _ = (module M : Ssssssssssssssssssss)

(* at the limit *)
let _ = (module M : Sssssssssssssssssssss)

(* above the limit *)
let _ = (module M : Ssssssssssssssssssssss)

(* [: S)] alone is above the limit *)
let _ = (module M : Sssssssssssssssssssssssssssss)

(* the module expression alone fills the line *)
let _ = (module Mmmmmmmmmmmmmmmmmmmmmmmmm : S)

(* comment before the colon *)
let _ = (module M (* c *) : S)

let _ = (module M (* c *) : Ssssssssssss)

let _ = (module M (* c *) : Sssssssssssss)

let _ = (module M (* c *) : Ssssssssssssss)

let _ = (module M (* a longer comment *) : Sssssssssssss)

(* comment after the colon *)
let _ = (module M : (* c *) S)

let _ = (module M : (* c *) Ssssssssssss)

let _ = (module M : (* c *) Sssssssssssss)

let _ = (module M : (* c *) Ssssssssssssss)

let _ = (module M : (* a longer comment *) Sssssssssssss)

(* comments on both sides of the colon *)
let _ = (module M (* c *) : (* d *) S)

let _ = (module M (* c *) : (* d *) Sssss)

let _ = (module M (* c *) : (* d *) Ssssss)

let _ = (module M (* c *) : (* d *) Sssssss)
