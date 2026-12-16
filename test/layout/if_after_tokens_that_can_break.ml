(* A long comment before the [if] *)

let x =
  [ (* a comment which is long enough to need its own line, or even two of them, like here *) (if Map.length pruned_some_dirs = Map.length some_dirs then a else b) ]

let x =
  foo + (* a comment which is long enough to need its own line, or even two of them, like here *) (if Map.length pruned_some_dirs = Map.length some_dirs then a else b)

(* A condition that doesn't fit on the line *)

let x =
  [ (if Map.length pruned_some_dirs_aaaaaaaaaaaaaaaaaaaaa = Map.length some_dirs_bbbbbbbbbbbbbbbbbbbbbbbbbbb then a else b) ]

let x =
  foo :: (if Map.length pruned_some_dirs_aaaaaaaaaaaaaaaaaaaaa = Map.length some_dirs_bbbbbbbbbbbbbbbbbbbbbbbbbbb then a else b)
