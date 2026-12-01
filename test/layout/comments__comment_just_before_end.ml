module type S = sig
  val compute_response : state:t -> query:query -> response

  (* Once there are multiple versions of an RPC, it will probably make more sense for RPCs
     to generate their own implementations. *)
end

module M = struct
  let x = 1
(* c *)
end
