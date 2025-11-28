(* Hwk 06 Mastery. 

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

  | Ref of value ref

(* See the comment below in the definition of `expr` for adding lists
   to your language. You would then want to add a corresponding value
   for lists.  The construct below would be useful for this.
 *)
(*
  | ListVal of value list
 *)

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

  | LetRec of string * expr * expr
  | If of expr * expr * expr

(* If you wanted to add lists to your langauge, to complement the
   integers, booleans, and functions in your language, you can add
   these consructs. Adding lists is completely optional and you should
   do it just to learn more about building interpreters for languages
   with interesting features.  *)
(*
  | Nil
  | Cons of expr * expr
  | Head of expr
  | Tail of expr
  | IsEmpty of expr
 *)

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

  | If (c, t, e) -> 
        freevars c @ freevars t @ freevars e

  | LetRec (x, e1, e2) ->
        List.filter (fun y -> y <> x) (freevars e1 @ freevars e2)


(* Part 2: evaluation *)

exception DivisionByZero of value
exception UnboundVariable of string
exception IncorrectType of string

exception HeadOfEmptyList 
exception TailOfEmptyList 


let rec lookup (n : string) (env : environment) : value =
  match env with
  | [] -> raise (UnboundVariable n)
  | (y, v) :: rest ->
       if n = y then v
       else lookup n rest

let rec eval (e:expr) (env: environment) : value =
  match e with
  | Val v -> v

  | Id x -> 
      (match lookup x env with
       | Ref r -> !r 
       | v -> v)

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

  | If (cond, e_then, e_else) ->
        ( match eval cond env with
          | Bool true -> eval e_then env
          | Bool false -> eval e_else env
          | _ -> raise (IncorrectType "If")
        )

  | Lam (x, body) -> 
        let fvars = freevars (Lam (x, body)) in
        let closure_env = List.map (fun v -> (v, lookup v env)) fvars in
        Closure (x, body, closure_env)

  | LetRec (name, def, body) ->
      let recRef = ref (Int 999) in
      let new_env = (name, Ref recRef) :: env in
      let func_val = eval def new_env in
      recRef := func_val;
      eval body new_env

  | App (e1, e2) ->
      let v1 = eval e1 env in
      let v2 = eval e2 env in
      let rec get_closure v = 
        match v with
        | Ref r -> get_closure !r
        | _ -> v
      in
      ( match get_closure v1 with
        | Closure (param, body, clo_env) ->
             eval body ((param, v2) :: clo_env)
        | _ -> raise (IncorrectType "App")
      )