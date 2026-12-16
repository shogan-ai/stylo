type t (* some comment long enough to break the line *)

type t = t1 * t2 (* some comment long enough to break the line *)

type t = t1 -> t2 (* some comment long enough to break the line *)

type t = t0 * t1 -> t2 (* some comment long enough to break the line *)

type t = t1 -> t2 @ some_mod (* some comment long enough to break the line *)

type t = Gadt : t1 -> t2 (* some comment long enough to break the line *)

type t = A | Gadt : t1 -> t2 (* some comment long enough to break the line *)

val x : t1 (* some comment long enough to break the line *)

val x : t1 * t2 (* some comment long enough to break the line *)

val x : t1 -> t2 (* some comment long enough to break the line *)

val x : layout_ t1. t1 (* some comment long enough to break the line *)
