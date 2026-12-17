(* Without comments, [(struct] stays next to the functor, even when that doesn't fit. *)

module M = Some_module.Make_with_a_name_which_is_quite_long (struct
    let x = 1
  end)

module M = Some_module.Make_with_a_name_which_is_even_longer_here (struct
    let x = 1
  end)

(* Before the parenthesis *)

module M = Some_module.Make (* c *) (struct
    let x = 1
  end)

module M = Some_module.Make
(* c *)
(* d *)
(struct
    let x = 1
  end)

module M = Some_module.Make (* a comment which is rather long, here *) (struct
    let x = 1
  end)

module M = Some_module.Make (* a comment
on two lines *) (struct
    let x = 1
  end)

include Some_module.Make (* a comment which is rather long, here *) (struct
    let x = 1
  end)

let f =
  let module M = Some_module.Make (* a comment which is rather long *) (struct
      let x = 1
    end)
  in
  M.x

(* After the parenthesis *)

module M = Some_module.Make ((* c *) struct
    let x = 1
  end)

module M = Some_module.Make ((* a comment which is rather long, here it is *) struct
    let x = 1
  end)

(* Around [end] *)

module M = Some_module.Make (struct
    let x = 1
    (* c *)
  end (* d *)) (* e *)
