(* The blank line after a floating doc comment must stay: without it, the doc
   comment would attach to the next field. *)

class type c = object
  (** Floating, at the start *)

  method a : int

  (** Floating, between two fields *)

  val b : int

  (** Two floating ones: the first *)

  (** and the second *)

  method c : int

  (** Floating, at the end *)

end

(* Attached to a field *)

class type c = object
  (** Before a *)
  method a : int

  method b : int
  (** After b *)

  val c : int
  (** After c *)

  (** Before d *)
  method d : int

  method e : int
  (** After e *)
end

(* Without doc comments *)

class type c = object
  inherit foo
  method a : int

  val b : int
  [@@@floating]
  constraint 'a = int
end
