let g = function
  | { (* a comment after the brace *) field_a = Some value_of_field_a; field_b = (x, y, z) } -> ()

let h = function
  | { field_a = Some value_of_field_a; (* a comment after the semicolon *) field_b = (x, y, z) } -> ()
