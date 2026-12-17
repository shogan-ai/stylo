(* A comment before the [let] *)

let x = f ((* a comment *) let some_variable = compute_the_value_of some_argument in use some_variable)

let x = f ((* a comment which is long enough to need its own line, or even two of them *) let some_variable = compute_the_value_of some_argument in use some_variable)

let x = f ((* a comment *) let some_variable = compute_the_value_of some_argument_aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa b in use some_variable)

let x = [ (* a comment which is long enough to need its own line, or even two of them, like here *) (let some_variable = compute_the_value_of some_argument in use some_variable) ]

let x = foo + (* a comment which is long enough to need its own line, or even two of them, like here *) (let some_variable = compute_the_value_of some_argument in use some_variable)

let x = foo :: (* a comment which is long enough to need its own line, or even two of them, like here *) (let some_variable = compute_the_value_of some_argument in use some_variable)

let x = { (* a comment which is long enough to need its own line, or even two of them, like here *) a = (let some_variable = compute_the_value_of some_argument in use some_variable) }

(* A short binding *)

let x = foo + (let some_variable = compute_the_value_of some_argument in use some_variable some_other_variable)

let x = [ (let some_variable = compute_the_value_of some_argument in use some_variable some_other_variable) ]

let x = foo :: (let some_variable = compute_the_value_of some_argument in use some_variable some_other_variable)

let x = foo >>= fun y -> let some_variable = compute_the_value_of some_argument in use some_variable some_other_variable

(* A binding that doesn't fit on the line *)

let x = f (let some_variable = compute_the_value_of some_argument_aaaaaaaaaaaaaaaaaaa some_other_argument_bbbbbbbbbbbbbbb in use some_variable)

let x = [ (let some_variable = compute_the_value_of some_argument_aaaaaaaaaaaaaaaaaaa some_other_argument_bbbbbbbbbbbbbbb in use some_variable) ]

let x = foo + (let some_variable = compute_the_value_of some_argument_aaaaaaaaaaaaaaaaaaa some_other_argument_bbbbbbbbbbbbbbb in use some_variable)

let x = foo :: (let some_variable = compute_the_value_of some_argument_aaaaaaaaaaaaaaaaaaa some_other_argument_bbbbbbbbbbbbbbb in use some_variable)

let x = [ foo; (let some_function some_param = match some_param with A -> a | B -> b in some_function y) ]

let x = foo :: (let some_function some_param = match some_param with A -> a | B -> b in some_function y)

let x = foo + (let some_function some_param = match some_param with A -> a | B -> b in some_function y)

let x = foo, (let some_function some_param = match some_param with A -> a | B -> b in some_function y)

let x = if (let some_function some_param = match some_param with A -> a | B -> b in some_function y) then a else b

let x = match (let some_function some_param = match some_param with A -> a | B -> b in some_function y) with a -> b
