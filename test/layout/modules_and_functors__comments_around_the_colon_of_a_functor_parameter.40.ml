module F (X (* c *) : Some_module_type_with_a_long_name) = struct end

module F (X : (* c *) Some_module_type_with_a_long_name) = struct end

module F (X : (* a longer comment here *) Some_module_type_with_a_long_name) = struct end

module F (X : (* c *) sig val x : int end) = struct end

module type T = functor (X : (* a longer comment here *) Some_module_type_with_a_long_name) -> S

module type T = (X : (* a longer comment here *) Some_module_type_with_a_long_name) -> S

module F (X : (* a longer comment here *) sig val x : int end) = struct end

module F (Xxxxxxxxxxxxxxxxxxxxxxxxx : sig val x : int end) = struct end

module F (X : (* c *) module type of Some_module_with_a_long_name) = struct end

module F (X : module type of struct let x = 1 end) = struct end
