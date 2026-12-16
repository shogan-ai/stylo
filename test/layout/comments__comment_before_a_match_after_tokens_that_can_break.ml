let x =
  [ (* a comment which is long enough to need its own line, or even two of them, like here *) (match Location.to_string office with A -> 1 | B -> 2) ]

let x =
  foo + (* a comment which is long enough to need its own line, or even two of them, like here *) (match Location.to_string office with A -> 1 | B -> 2)

let x =
  foo :: (* a comment which is long enough to need its own line, or nearly all *) (match Location.to_string office with A -> 1 | B -> 2)
