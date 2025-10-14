let rec list_zip_exn (lst1 : 'a list) (lst2 : 'b list) : ('a * 'b) list =
  match (lst1, lst2) with
  | ([], []) -> []
  | (x::xs, y::ys) -> (x, y) :: list_zip_exn xs ys
  | _ -> raise (Invalid_argument "lists not the same size")

let rec list_zip_opt (lst1 : 'a list) (lst2 : 'b list) : (('a * 'b) list) option =
  match (lst1, lst2) with
  | ([], []) -> Some []
  | (x::xs, y::ys) ->
      (match list_zip_opt xs ys with
       | Some zs -> Some ((x, y) :: zs)
       | None -> None)
  | _ -> None

let rec list_unzip (lst : ('a * 'b) list) : ('a list * 'b list) =
  match lst with
  | [] -> ([], [])
  | (x, y)::xs ->
      let (xb, yb) = list_unzip xs in
      (x::xb, y::yb)

type 'a lb_tree = Leaf of 'a
                | Branch of 'a lb_tree * 'a * 'a lb_tree

let lb_t1 = Leaf 4
let lb_t2 = Leaf 2
let lb_t3 = Branch (Leaf 2, 3, Leaf 4)
let lb_t4 = Branch (Leaf "2", "3", Leaf "4")
let lb_t5 = Branch (Branch (Leaf 1, 4, Leaf 2),
                    5,
                    Branch (Branch (Leaf 2, 1, Leaf 3),
                            3,
                            Leaf 1)
              )
let lb_t6 = Branch (Branch (Leaf "1", "4", Leaf "2"),
                    "5",
                    Branch (Branch (Leaf "2", "1", Leaf "3"),
                            "3",
                            Leaf "1")
              )
              
let rec lb_tree_zip_exn (t1 : 'a lb_tree) (t2 : 'b lb_tree) : ('a * 'b) lb_tree =
  match (t1, t2) with
  | (Leaf x, Leaf y) -> Leaf (x, y)
  | (Branch (l1, x, r1), Branch (l2, y, r2)) ->
      Branch (lb_tree_zip_exn l1 l2, (x, y), lb_tree_zip_exn r1 r2)
  | _ -> raise (Invalid_argument "trees not the same shape")

let rec lb_tree_zip_opt (t1 : 'a lb_tree) (t2 : 'b lb_tree)
  : (('a * 'b) lb_tree) option =
  match (t1, t2) with
  | (Leaf x, Leaf y) -> Some (Leaf (x, y))
  | (Branch (l1, x, r1), Branch (l2, y, r2)) ->
      (match lb_tree_zip_opt l1 l2, lb_tree_zip_opt r1 r2 with
       | Some zl, Some zr -> Some (Branch (zl, (x, y), zr))
       | _ -> None)
  | _ -> None

let rec lb_tree_unzip (t : ('a * 'b) lb_tree)
  : ('a lb_tree * 'b lb_tree) =
  match t with
  | Leaf (x, y) -> (Leaf x, Leaf y)
  | Branch (l, (x, y), r) ->
      let (l1, l2) = lb_tree_unzip l in
      let (r1, r2) = lb_tree_unzip r in
      (Branch (l1, x, r1), Branch (l2, y, r2))