type t
type nest_fun := Document.t -> Document.t

val implied_nest : t option -> nest_fun
val mk : ?indent:int -> Document.t -> Document.t -> t
val tight : ?indent:int -> Document.t -> t
val spaced : ?indent:int -> Document.t -> t

(** [;] followed by a non-breaking space, for separators in lists, arrays and
    records. *)
val semi : t

val ( + ) : t option -> t -> t * nest_fun
val group_with : t option -> Document.t -> Document.t * nest_fun
