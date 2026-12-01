let f ?(x = some_function_with_a_long_name argument_one argument_two) () = x

let f ?(x : some_type_name = some_function_with_a_long_name argument_one) () = x

let f ?(some_rather_long_parameter_name : some_rather_long_type_name = default_value) () = x

let f ?x:(y = some_function_with_a_long_name argument_one argument_two) () = y

let f ?x:(y : some_type_name = some_function_with_a_long_name argument_one) () = y

let f = fun ?(x = some_function_with_a_long_name argument_one argument_two) () -> x

let f = fun ?x:(y = some_function_with_a_long_name argument_one argument_two) () -> y
