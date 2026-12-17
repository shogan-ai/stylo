(* The header fits on the line *)

module M = (* short *) struct
  let x = 1
end

module M =
(* This signature constraint reminds us to add unit tests when functions are added to [Generic]. *)
struct
  let x = 1
end

module M (X : S) : S with type t = X.t =
(* This signature constraint reminds us to add unit tests when functions are added to [Generic]. *)
struct
  let x = 1
end

(* The header doesn't fit on the line *)

module M (X : sig type t end) = (* short *) struct
  let x = 1
end

module M (X : sig type t end) =
(* On its own line *)
struct
  let x = 1
end

module M (X : sig type t end) : S =
(* This signature constraint reminds us to add unit tests when functions are added to [Generic]. *)
struct
  let x = 1
end

module M (X : Some_signature with type t = int) (Y : Another_signature with type t = string) : S =
(* On its own line *)
struct
  let x = 1
end
