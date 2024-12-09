A one file parser written in OCaml.

Includes arithmetic, variables, function definitions, basic type
checking, redexs and contractums

Examples:
let e0 = Int 3
let e1 = Add (Int 1, Int 2)
let e2 = Add (Int 3, e1)
let e3 = Sub (e1, Int 1)
let e4 = Mul (e1, Int 4)
let e5 = Div (Int 6, Int 2)

let l0 = Let ("x", Int 3, Add (Id "x", Int 1))
let l1 = Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))
let l2 = Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))

let l3 = Add (l1, l2)
let l4 = Add (l1, l1)
let l5 = Let ("n", Add (Int 1, Int 2), 
              Let ("m", Add (Int 3, Int 4), Add (Id "n", Id "m")))
let l6 = Let ("n", l1, Add (Id "n", l2))

let inc = Fun ("x", Add (Id "x", Int 1))

let inc3 = App (inc, Int 3)
let inc4 = App (inc, App (inc, Int 3))

let add = Fun ("x", Fun ("y", Add (Id "x", Id "y")))
let add12 = App (App (add, Int 1), Int 2)

let a1 = App (App (add, App (inc, Int 1)), Int 2)

Type error example:
Add (Int 3, Fun ("x", Add (Int 1, Id "x")))
