module Make (M : sig
    type query [@@deriving bin_io]

    include Description
  end) =
struct
  include M
end

module type K = (X : sig
    val x : int
    val y : int
    val z : int
    val w : int
    val v : int
  end) -> T
