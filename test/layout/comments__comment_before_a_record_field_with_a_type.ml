let f = function
  | { (* c0 *) field_a : some_type = Some value_of_field_a; (* c1 *) field_b : other = (x, y, z) } -> ()

let x =
  { (* c0 *) field_a : some_type = Some value_of_field_a; (* c1 *) field_b : other = (x, y, z); c }
