type t =
  { foo: int

  (* comment for bar *)
  ; bar : int }

type t =
  { foo: int
  (* comment for bar *)
  ; bar : int }

type t =
  { foo: int (* comment for foo *)
  ; bar : int }

type t =
  { foo: int
    (* comment for foo? *)
  ; bar : int }

let x =
  { foo = 1

  (* comment for bar *)
  ; bar = 2 }

let x =
  { foo = 1
  (* comment for bar *)
  ; bar = 2 }

let { foo
    (* comment for bar *)
    ; bar } = x

let l =
  [ 1
  (* comment for 2 *)
  ; 2 ]

let _ =
  f x
  (* comment for g *)
  ; g y

type t = < foo : int
         (* comment for bar *)
         ; bar : int >
