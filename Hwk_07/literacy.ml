(* Copy the contents of your `warmup.ml` file here, at the top
   of `literacy.ml`.
 *)

type formula = And  of formula * formula
	     | Implies of formula * formula
             | Or of formula * formula
	     | Not of formula 
	     | Prop of string
	     | True
             | False	

type subst = (string * bool) list


(* Some tautologies *)

(* P or (not P) *)
let t1 = Or (Prop "P", Not (Prop "P"))

(* P -> P *)
let t2 = Implies (Prop "P", Prop "P")

(* P -> Q or Q -> P *)
let t3 = Or (Implies (Prop "P", Prop "Q"), Implies (Prop "Q", Prop "P"))

(* (not P or Q) or (not Q or P) 
   - logically the same as t3 *)
let t4 = Or (Or ( Not (Prop "P"), Prop "Q"), Or ( Not (Prop "Q"), Prop "P"))



(* Some formulas that are not tautologies *)

(* P or Q *)
let nt1 = Or (Prop "P", Prop "Q")

(* P and Q *)
let nt2 = And (Prop "P", Prop "Q")

(* (P && Q) || (R -> Q) *)
let nt3 = Or (And ( Prop "P", Prop "Q"), Implies (Prop "R", Prop "Q"))


(* This functions might be called from inside `freevars`. *)
let rm_duplicates (lst: 'a list) : 'a list =
  let collect_unique to_keep elem =
    if List.mem elem to_keep then to_keep else elem::to_keep
  in List.rev (List.fold_left collect_unique [] lst)



let freevars (e: formula) : string list =
  let rec aux f =
    match f with
    | Prop s -> [s]
    | True | False -> []
    | Not x -> aux x
    | And (l,r) | Or (l,r) | Implies (l,r) -> (aux l) @ (aux r)
  in
  rm_duplicates (aux e)


let rec eval (f: formula) (env: (string * bool) list) : bool =
  let rec lookup (n : string) (env : subst) : bool =
    match env with
    | [] -> raise (Failure ("unbound variable: " ^ n))
    | (y, v) :: rest ->
        if n = y then v
        else lookup n rest
  in
  match f with
  | True -> true
  | False -> false
  | Prop s -> lookup s env
  | Not x -> not (eval x env)
  | And (a,b) -> (eval a env) && (eval b env)
  | Or  (a,b) -> (eval a env) || (eval b env)
  | Implies (a,b) -> (not (eval a env)) || (eval b env)


let rec try_option (env_so_far: subst) (free_vars: string list) (f: formula) : 
          subst option =
          match free_vars with
          | [] ->
            if eval f env_so_far = false then Some env_so_far
            else None

          | x :: rest ->
            let env_true = (x, true) :: env_so_far in
            match try_option env_true rest f with
            | Some subst -> Some subst
            | None ->
                let env_false = (x, false) :: env_so_far in
                try_option env_false rest f

(* You should not change this function. *)
let tautology_checker_option (f:formula) : subst option =
  try_option [] (freevars f) f


