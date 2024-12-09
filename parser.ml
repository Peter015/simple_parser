type expr 
  = Int of int

  | Add of expr * expr
  | Sub of expr * expr
  | Mul of expr * expr
  | Div of expr * expr

  | Id of string
  | Let of string * expr * expr

  | App of expr * expr
  | Fun of string * expr

  | Cursor of expr

let rec freevars (e: expr) : string list =
  match e with
  | Int i -> [ ]
  | Add (e1, e2) | Sub (e1, e2) | Mul (e1, e2) | Div (e1, e2) 
    -> freevars e1 @ freevars e2
  | Id n -> [n]
  | Let (n, be, body) -> freevars be @ 
                           List.filter (fun n' -> n' <> n) (freevars body)
  | App (e1, e2) -> freevars e1 @ freevars e2
  | Fun (x, e) -> List.filter (fun n -> n <> x) (freevars e)
  | Cursor (e') -> freevars e'

let rec substitute (n: string) (new_expr: expr) (in_expr: expr) : expr =
  match in_expr with
  | Int _ -> in_expr
  | Add (e1, e2) -> Add (substitute n new_expr e1, substitute n new_expr e2)
  | Sub (e1, e2) -> Sub (substitute n new_expr e1, substitute n new_expr e2)
  | Mul (e1, e2) -> Mul (substitute n new_expr e1, substitute n new_expr e2)
  | Div (e1, e2) -> Div (substitute n new_expr e1, substitute n new_expr e2)

  | Id x when x = n -> new_expr
  | Id _ -> in_expr

  | Let (name, be, body) when name = n -> Let (name, substitute n new_expr be, body)
  | Let (name, be, body) -> Let (name, substitute n new_expr be, substitute n new_expr body)

  | App (e1, e2) -> App (substitute n new_expr e1, substitute n new_expr e2)
  | Fun (x, e) when x != n -> Fun (x, substitute n new_expr e)
  | Fun (x, e) -> in_expr

  | Cursor (e') -> substitute n new_expr e'


let is_value (e: expr) : bool =
  match e with
  | Int _ -> true
  | Fun (_, _) -> freevars e = []
  | _ -> false

exception TypeError
exception IdStep of string

let rec step (e:expr) : expr * expr =
  match e with
  | Int i -> (e, e)
  | Fun (_, _) -> (e, e)
  | Id n -> raise (IdStep n)

  | Add (Int e1, Int e2) -> (Cursor (Add (Int e1, Int e2)), Cursor (Int (e1 + e2)))
  | Add (e1, e2) when not (is_value e1) -> 
     let (e_with_redex, e_stepped) = step e1
     in (Add (e_with_redex, e2), Add (e_stepped, e2))
  | Add (e1, e2) when not (is_value e2) ->
     let (e_with_redex, e_stepped) = step e2 in
     (Add (e1, e_with_redex), Add (e1, e_stepped))

  | Sub (Int e1, Int e2) -> (Cursor (Sub (Int e1, Int e2)), Cursor (Int (e1 - e2)))
  | Sub (e1, e2) when not (is_value e1) ->
     let (e_with_redex, e_stepped) = step e1 in
     (Sub (e_with_redex, e2), Sub (e_stepped, e2))
  | Sub (e1, e2) when not (is_value e2) ->
     let (e_with_redex, e_stepped) = step e2 in
     (Sub (e1, e_with_redex), Sub (e1, e_stepped))

  | Mul (Int e1, Int e2) -> (Cursor (Mul (Int e1, Int e2)), Cursor (Int (e1 * e2)))
  | Mul (e1, e2) when not (is_value e1) ->
     let (e_with_redex, e_stepped) = step e1 in
     (Mul (e_with_redex, e2), Mul (e_stepped, e2))
  | Mul (e1, e2) when not (is_value e2) ->
     let (e_with_redex, e_stepped) = step e2 in
     (Mul (e1, e_with_redex), Mul (e1, e_stepped))

  | Div (Int e1, Int e2) -> (Cursor (Div (Int e1, Int e2)), Cursor (Int (e1 / e2)))
  | Div (e1, e2) when not (is_value e1) ->
     let (e_with_redex, e_stepped) = step e1 in
     (Div (e_with_redex, e2), Div (e_stepped, e2))
  | Div (e1, e2) when not (is_value e2) ->
     let (e_with_redex, e_stepped) = step e2 in
     (Div (e1, e_with_redex), Div (e1, e_stepped))

  | Add (_, _) | Sub (_, _) | Mul (_, _) | Div (_, _) -> raise TypeError

  | Let (name, be, body) when is_value be -> (Cursor (Let (name, be, body)), Cursor (substitute name be body))
  | Let (name, be, body) -> let (be_with_redex, be_stepped) = step be in
                            (Let (name, be_with_redex, body), Let (name, be_stepped, body))

  | App (Fun (param, body), arg) when is_value arg ->
     (Cursor (App (Fun (param, body), arg)), Cursor (substitute param arg body))
  | App (f, arg) when not (is_value f) -> let (f_with_redex, f_stepped) = step f in
                                          (App (f_with_redex, arg), App (f_stepped, arg))
  | App (f, arg) when not (is_value arg) -> let (arg_with_redex, arg_stepped) = step arg in
                                            (App (f, arg_with_redex), App (f, arg_stepped))
  | App (_, _) -> raise TypeError
  | Cursor _ -> (e, e)

let rec strip_cursor (e:expr) : expr =
  match e with
  | Int _ -> e

  | Add (e1, e2) -> Add (strip_cursor e1, strip_cursor e2)
  | Sub (e1, e2) -> Sub (strip_cursor e1, strip_cursor e2)
  | Mul (e1, e2) -> Mul (strip_cursor e1, strip_cursor e2)
  | Div (e1, e2) -> Div (strip_cursor e1, strip_cursor e2)

  | Let (n, def, body) -> Let (n, strip_cursor def, strip_cursor body)
  | Id _ -> e

  | App (e1, e2) -> App (strip_cursor e1, strip_cursor e2)
  | Fun (x, body) -> Fun (x, strip_cursor body)

  | Cursor e -> strip_cursor e


let rec trace (e: expr) : (expr * expr) list =
  if is_value e
  then []
  else let (e_with_redex, e_stepped) = step e
       in
       (e_with_redex, e_stepped) :: trace (strip_cursor e_stepped)

let eval (e: expr) : expr =
  let rec last (lst: 'a list) : 'a =
    match lst with
    | [] -> raise (Failure "last")
    | [x] -> x
    | _::xs -> last xs
  in
  if is_value e
  then e
  else 
    match last (trace e) with
    | (_, result) -> strip_cursor result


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


let _ =
  assert (eval l0 = Int 4);
  assert (step l0 = (Cursor (Let ("x", Int 3, Add (Id "x", Int 1))),
                     Cursor (Add (Int 3, Int 1))));
  
  (* Asserts for arithmetic expressions *)
  assert (eval e0 = Int 3);
  assert (step e0 = (Int 3, Int 3));
  assert (trace e0 =  []);


  assert (eval e1 = Int 3);
  assert (step e1 = (Cursor (Add (Int 1, Int 2)), Cursor (Int 3)));
  assert (trace e1 =
      [(Cursor (Add (Int 1, Int 2)),
        Cursor (Int 3))]
    );

  assert (eval e2 = Int 6);
  assert (step e2 = (Add (Int 3, Cursor (Add (Int 1, Int 2))),
                     Add (Int 3, Cursor (Int 3))));
  assert (trace e2 =
      [(Add (Int 3, Cursor (Add (Int 1, Int 2))),
        Add (Int 3, Cursor (Int 3)));
       (Cursor (Add (Int 3, Int 3)),
        Cursor (Int 6))]
    );

  assert (eval e3 = Int 2);
  assert (step e3 = (Sub (Cursor (Add (Int 1, Int 2)), Int 1),
                     Sub (Cursor (Int 3), Int 1)));
  assert (trace e3 =
      [(Sub (Cursor (Add (Int 1, Int 2)), Int 1), Sub (Cursor (Int 3), Int 1));
       (Cursor (Sub (Int 3, Int 1)), Cursor (Int 2))]
    );

  assert (eval e4 = Int 12);
  assert (step e4 = (Mul (Cursor (Add (Int 1, Int 2)), Int 4),
                     Mul (Cursor (Int 3), Int 4)));
  assert (trace e4 =
      [(Mul (Cursor (Add (Int 1, Int 2)), Int 4), Mul (Cursor (Int 3), Int 4));
       (Cursor (Mul (Int 3, Int 4)), Cursor (Int 12))]
    );

  assert (eval e5 = Int 3);
  assert (step e5 = (Cursor (Div (Int 6, Int 2)), Cursor (Int 3)));
  assert (trace e5 =
      [(Cursor (Div (Int 6, Int 2)),
        Cursor (Int 3))]
    );

  (* Asserts for substitute *)
  assert (substitute "x" (Int 3) (Add (Mul (Id "x", Int 2), Sub (Id "x", Id "y"))) =
            Add (Mul (Int 3, Int 2), Sub (Int 3, Id "y")));

  assert (substitute "y" (Int 4)
            (Add (Id "y",
                  Let ("x", Add (Id "y", Int 2),
                       Mul (Id "x", Id "y"))
               )) =
            Add (Int 4, Let ("x", Add (Int 4, Int 2), Mul (Id "x", Int 4))));

  assert (substitute "x" (Int 4)
            (Add (Id "x",
                  Let ("x", Add (Id "x", Int 2),
                       Mul (Id "x", Int 3))
               )) =
            Add (Int 4, Let ("x", Add (Int 4, Int 2), Mul (Id "x", Int 3))));

  (* Asserts for let expresions *)
  assert (eval l0 = Int 4);
  assert (step l0 = (Cursor (Let ("x", Int 3, Add (Id "x", Int 1))),
                     Cursor (Add (Int 3, Int 1))));
  assert (trace l0 =
     [(Cursor (Let ("x", Int 3, Add (Id "x", Int 1))),
       Cursor (Add (Int 3, Int 1)));
      (Cursor (Add (Int 3, Int 1)),
       Cursor (Int 4))]
    );

  assert (eval l1 = Int 9);
  assert (step l1 = (Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
                     Let ("n", Cursor (Int 5), Add (Id "n", Int 4))));
  assert (trace l1 =
      [(Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
        Let ("n", Cursor (Int 5), Add (Id "n", Int 4)));
       (Cursor (Let ("n", Int 5, Add (Id "n", Int 4))),
        Cursor (Add (Int 5, Int 4)));
       (Cursor (Add (Int 5, Int 4)),
        Cursor (Int 9))]
    );

  assert (eval l2 = Int 8);
  assert (step l2 = (Let ("m", Cursor (Mul (Int 4, Int 3)), Sub (Id "m", Int 4)),
                     Let ("m", Cursor (Int 12), Sub (Id "m", Int 4))));
  assert (trace l2 =
      [(Let ("m", Cursor (Mul (Int 4, Int 3)), Sub (Id "m", Int 4)),
        Let ("m", Cursor (Int 12), Sub (Id "m", Int 4)));
       (Cursor (Let ("m", Int 12, Sub (Id "m", Int 4))),
        Cursor (Sub (Int 12, Int 4)));
       (Cursor (Sub (Int 12, Int 4)),
        Cursor (Int 8))]
    );

  assert (eval l3 = Int 17);
  assert (step l3 = (Add (Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))),
        Add (Let ("n", Cursor (Int 5), Add (Id "n", Int 4)),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))));
  assert (trace l3 =
      [(Add (Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))),
        Add (Let ("n", Cursor (Int 5), Add (Id "n", Int 4)),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))));
       (Add (Cursor (Let ("n", Int 5, Add (Id "n", Int 4))),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))),
        Add (Cursor (Add (Int 5, Int 4)),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))));
       (Add (Cursor (Add (Int 5, Int 4)),
             Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))),
        Add (Cursor (Int 9), Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))));
       (Add (Int 9, Let ("m", Cursor (Mul (Int 4, Int 3)), Sub (Id "m", Int 4))),
        Add (Int 9, Let ("m", Cursor (Int 12), Sub (Id "m", Int 4))));
       (Add (Int 9, Cursor (Let ("m", Int 12, Sub (Id "m", Int 4)))),
        Add (Int 9, Cursor (Sub (Int 12, Int 4))));
       (Add (Int 9, Cursor (Sub (Int 12, Int 4))),
        Add (Int 9, Cursor (Int 8)));
       (Cursor (Add (Int 9, Int 8)),
        Cursor (Int 17))]
    );

  assert (eval l4 = Int 18);
  assert (step l4 = (Add (Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
                          Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))),
                     Add (Let ("n", Cursor (Int 5), Add (Id "n", Int 4)),
                          Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4)))));
  assert (trace l4 =
      [(Add (Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
             Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))),
        Add (Let ("n", Cursor (Int 5), Add (Id "n", Int 4)),
             Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))));
       (Add (Cursor (Let ("n", Int 5, Add (Id "n", Int 4))),
             Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))),
        Add (Cursor (Add (Int 5, Int 4)),
             Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))));
       (Add (Cursor (Add (Int 5, Int 4)),
             Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))),
        Add (Cursor (Int 9), Let ("n", Add (Int 2, Int 3), Add (Id "n", Int 4))));
       (Add (Int 9, Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4))),
        Add (Int 9, Let ("n", Cursor (Int 5), Add (Id "n", Int 4))));
       (Add (Int 9, Cursor (Let ("n", Int 5, Add (Id "n", Int 4)))),
        Add (Int 9, Cursor (Add (Int 5, Int 4))));
       (Add (Int 9, Cursor (Add (Int 5, Int 4))),
        Add (Int 9, Cursor (Int 9)));
       (Cursor (Add (Int 9, Int 9)),
        Cursor (Int 18))]
    );

  assert (eval l5 = Int 10);
  assert (step l5 = (Let ("n", Cursor (Add (Int 1, Int 2)),
                          Let ("m", Add (Int 3, Int 4), Add (Id "n", Id "m"))),
                     Let ("n", Cursor (Int 3),
                          Let ("m", Add (Int 3, Int 4), Add (Id "n", Id "m")))));
  assert (trace l5 =
      [(Let ("n", Cursor (Add (Int 1, Int 2)),
             Let ("m", Add (Int 3, Int 4), Add (Id "n", Id "m"))),
        Let ("n", Cursor (Int 3),
             Let ("m", Add (Int 3, Int 4), Add (Id "n", Id "m"))));
       (Cursor
          (Let ("n", Int 3, Let ("m", Add (Int 3, Int 4), Add (Id "n", Id "m")))),
        Cursor (Let ("m", Add (Int 3, Int 4), Add (Int 3, Id "m"))));
       (Let ("m", Cursor (Add (Int 3, Int 4)), Add (Int 3, Id "m")),
        Let ("m", Cursor (Int 7), Add (Int 3, Id "m")));
       (Cursor (Let ("m", Int 7, Add (Int 3, Id "m"))),
        Cursor (Add (Int 3, Int 7)));
       (Cursor (Add (Int 3, Int 7)),
        Cursor (Int 10))]
    );

  assert (eval l6 = Int 17);
  assert (step l6 =
      (Let ("n", Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
            Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))),
       Let ("n", Let ("n", Cursor (Int 5), Add (Id "n", Int 4)),
            Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))))));
  assert (trace l6 =
      [(Let ("n", Let ("n", Cursor (Add (Int 2, Int 3)), Add (Id "n", Int 4)),
             Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))),
        Let ("n", Let ("n", Cursor (Int 5), Add (Id "n", Int 4)),
             Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))));
       (Let ("n", Cursor (Let ("n", Int 5, Add (Id "n", Int 4))),
             Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))),
        Let ("n", Cursor (Add (Int 5, Int 4)),
             Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))));
       (Let ("n", Cursor (Add (Int 5, Int 4)),
             Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))),
        Let ("n", Cursor (Int 9),
             Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))));
       (Cursor
          (Let ("n", Int 9,
                Add (Id "n", Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4))))),
        Cursor (Add (Int 9, Let ("m", Mul (Int 4, Int 3), Sub (Id "m", Int 4)))));
       (Add (Int 9, Let ("m", Cursor (Mul (Int 4, Int 3)), Sub (Id "m", Int 4))),
        Add (Int 9, Let ("m", Cursor (Int 12), Sub (Id "m", Int 4))));
       (Add (Int 9, Cursor (Let ("m", Int 12, Sub (Id "m", Int 4)))),
        Add (Int 9, Cursor (Sub (Int 12, Int 4))));
       (Add (Int 9, Cursor (Sub (Int 12, Int 4))),
        Add (Int 9, Cursor (Int 8)));
       (Cursor (Add (Int 9, Int 8)),
        Cursor (Int 17))]
    );




  (* Asserts for functions *)
  assert (eval inc3 = Int 4);
  assert (step inc3 = (Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 3)),
                       Cursor (Add (Int 3, Int 1))));
  assert (trace inc3 =
      [(Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 3)),
        Cursor (Add (Int 3, Int 1)));
       (Cursor (Add (Int 3, Int 1)),
        Cursor (Int 4))]
    );

  assert (eval inc4 = Int 5);
  assert (step inc4 = (App (Fun ("x", Add (Id "x", Int 1)),
                            Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 3))),
                       App (Fun ("x", Add (Id "x", Int 1)),
                            Cursor (Add (Int 3, Int 1)))));
  assert (trace inc4 =
      [(App (Fun ("x", Add (Id "x", Int 1)),
             Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 3))),
        App (Fun ("x", Add (Id "x", Int 1)), Cursor (Add (Int 3, Int 1))));
       (App (Fun ("x", Add (Id "x", Int 1)), Cursor (Add (Int 3, Int 1))),
        App (Fun ("x", Add (Id "x", Int 1)), Cursor (Int 4)));
       (Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 4)),
        Cursor (Add (Int 4, Int 1)));
       (Cursor (Add (Int 4, Int 1)),
        Cursor (Int 5))]
    );

  assert (eval add12 = Int 3);
  assert (step add12 =
            (App (Cursor (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))), Int 1)),
                  Int 2),
             App (Cursor (Fun ("y", Add (Int 1, Id "y"))), Int 2)));
  assert (trace add12 =
      [(App (Cursor (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))), Int 1)), Int 2),
        App (Cursor (Fun ("y", Add (Int 1, Id "y"))), Int 2));
       (Cursor (App (Fun ("y", Add (Int 1, Id "y")), Int 2)),
        Cursor (Add (Int 1, Int 2)));
       (Cursor (Add (Int 1, Int 2)),
        Cursor (Int 3))]
    );

  assert (eval a1 = Int 4);
  assert (step a1 =
            (App
               (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))),
                     Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 1))),
                Int 2),
             App
               (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))),
                     Cursor (Add (Int 1, Int 1))),
                Int 2)));
  assert (trace a1 =
      [(App
          (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))),
                Cursor (App (Fun ("x", Add (Id "x", Int 1)), Int 1))),
           Int 2),
        App
          (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))),
                Cursor (Add (Int 1, Int 1))),
           Int 2));
       (App
          (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))),
                Cursor (Add (Int 1, Int 1))),
           Int 2),
        App (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))), Cursor (Int 2)), Int 2));
       (App (Cursor (App (Fun ("x", Fun ("y", Add (Id "x", Id "y"))), Int 2)), Int 2),
        App (Cursor (Fun ("y", Add (Int 2, Id "y"))), Int 2));
       (Cursor (App (Fun ("y", Add (Int 2, Id "y")), Int 2)),
        Cursor (Add (Int 2, Int 2)));
       (Cursor (Add (Int 2, Int 2)),
        Cursor (Int 4))]
    )
