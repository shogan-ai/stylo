let f =
  List.map l ~f:(fun element_of_the_list -> exclave_ Some (compute_something_with element_of_the_list))

let g = fun x -> exclave_ some_function_with_a_long_name x and_another_argument and_one_more_argument_here
