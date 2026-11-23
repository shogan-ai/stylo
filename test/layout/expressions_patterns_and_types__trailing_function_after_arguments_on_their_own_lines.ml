let x =
  some_value
  >>= some_function_with_a_long_name first_argument_of_the_function second_argument_of_it ~f:(fun x ->
    do_something_with x;
    do_something_else_with x)
