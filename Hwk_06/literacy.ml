(* Hwk 06 Literacy. 

   Extend the functions below to match all of the constructs
   in the type `expr`.

   Some of the parts to be filled in can be found in the 
   functions we developed in class in the `Expressions`
   directory.  If you use work from class please add a note
   to identify the work that is not originally yours.
 *)


type value 
  = Int of int
  | Bool of bool
  | Closure of string * expr * environment

and environment = (string * value) list
                               
and expr 
  = Val of value

  | Add of expr * expr
  | Sub of expr * expr
  | Mul of expr * expr
  | Div of expr * expr
  | Neg of expr 

  | Lt  of expr * expr
  | Gt  of expr * expr
  | Eq  of expr * expr
  | And of expr * expr
  | Or  of expr * expr
  | Not of expr

  | Let of string * expr * expr
  | Id  of string

  | Lam of string * expr
  | App of expr * expr


(* Part 1: free variables *)

let rec freevars (e: expr) : string list =
  match e with
  | Val _ -> []

  | Add (e1, e2)
  | Sub (e1, e2)
  | Mul (e1, e2)
  | Div (e1, e2)
  | Lt (e1, e2)
  | Gt (e1, e2)
  | Eq (e1, e2)
  | And (e1, e2)
  | Or  (e1, e2) ->
      freevars e1 @ freevars e2

  | Neg e1
  | Not e1 ->
      freevars e1

  | Id x -> [x]

  | Let (x, e1, e2) ->
    freevars e1 @
    List.filter (fun y -> y <> x) (freevars e2)

  | Lam (x, body) ->
    List.filter (fun y -> y <> x) (freevars body)

  | App (f, arg) ->
    freevars f @ freevars arg


(* Part 2: evaluation *)
exception DivisionByZero of value
exception UnboundVariable of string
exception IncorrectType of string

let rec lookup (n : string) (env : environment) : value =
  match env with
  | [] -> raise (UnboundVariable n)
  | (y, v) :: rest ->
       if n = y then v
       else lookup n rest

let rec eval (e:expr) (env: environment) : value =
  match e with
  | Val v -> v

  | Id x -> lookup x env

  | Add (e1, e2) ->
     ( match eval e1 env, eval e2 env with
       | Int v1, Int v2 -> Int (v1 + v2)
       | _ -> raise (IncorrectType "Add")
     )

  | Sub (e1, e2) ->
    ( match eval e1 env, eval e2 env with
      | Int v1, Int v2 -> Int (v1 - v2)
      | _ -> raise (IncorrectType "Sub")
     )

  
  | Mul (e1, e2) ->
      ( match eval e1 env, eval e2 env with
        | Int n1, Int n2 -> Int (n1 * n2)
        | _ -> raise (IncorrectType "Mul")
      )

  | Div (e1, e2) ->
    let v1 = eval e1 env in
    let v2 = eval e2 env in
    ( match v1, v2 with
      | Int n1, Int 0 -> raise (DivisionByZero (Int n1))
      | Int n1, Int n2 -> Int (n1 / n2)
      | _ -> raise (IncorrectType "Div")
    )

  | Neg e1 ->
      ( match eval e1 env with
        | Int n -> Int (-n)
        | _ -> raise (IncorrectType "Neg")
      )

  | Lt (e1, e2) ->
      ( match eval e1 env, eval e2 env with
        | Int n1, Int n2 -> Bool (n1 < n2)
        | _ -> raise (IncorrectType "Lt")
      )

  | Gt (e1, e2) ->
      ( match eval e1 env, eval e2 env with
        | Int n1, Int n2 -> Bool (n1 > n2)
        | _ -> raise (IncorrectType "Gt")
      )

  | Eq (e1, e2) ->
      ( match eval e1 env, eval e2 env with
        | Int n1, Int n2 -> Bool (n1 = n2)
        | Bool b1, Bool b2 -> Bool (b1 = b2)
        | _ -> raise (IncorrectType "Eq")
      )

  | And (e1, e2) ->
      ( match eval e1 env, eval e2 env with
        | Bool b1, Bool b2 -> Bool (b1 && b2)
        | _ -> raise (IncorrectType "And")
      )

  | Or (e1, e2) ->
      ( match eval e1 env, eval e2 env with
        | Bool b1, Bool b2 -> Bool (b1 || b2)
        | _ -> raise (IncorrectType "Or")
      )

  | Not e1 ->
      ( match eval e1 env with
        | Bool b -> Bool (not b)
        | _ -> raise (IncorrectType "Not")
      )

  | Let (x, e1, e2) ->
      let v1 = eval e1 env in
      let new_env = (x, v1) :: env in
      eval e2 new_env

  | Lam (x, body) -> 
        let vars = freevars e in
        let rec check_vars lst =
          match lst with
          | [] -> ()
          | v :: rest -> 
              let _ = lookup v env in
              check_vars rest
        in
        check_vars vars;
        Closure (x, body, env)

  | App (e1, e2) ->
      let f = eval e1 env in
      let arg = eval e2 env in
      ( match f with
        | Closure (param, body, f_env) ->
             let new_env = (param, arg) :: f_env in
             eval body new_env
        | _ -> raise (IncorrectType "App")
      )