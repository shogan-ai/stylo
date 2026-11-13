module M = struct
  module N = struct
    type t =
      [ `A
      | `A_constructor_whose_name_is_so_long_that_it_does_not_fit_on_the_line_after_the_pipe_ever
      ]

    type t =
      [ (* ah *) `A
      | (* oh *) `A_constructor_whose_name_is_so_long_that_it_does_not_fit_on_the_line_after_the_pipe_ever
      ]
  end
end
