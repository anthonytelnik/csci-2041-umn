type 'a zom_tree = Zero
                 | One of 'a
                 | Many of 'a zom_tree * 'a zom_tree
let zom_t0 = Zero
let zom_t1 = One 4
let zom_t2 = Many (One 2, One 4)
let zom_t3 = Many (Many (One 1, One 2),
                    Many (Many (One 2, One 3),
                            Zero)
              )
let zom_t4 = Many (Many (Many (One 2, One 3),
                            One 6),
                    Many (One 9, Zero)
              ) 

let rec max_int_string_pairs (pairs : (string * int) list) : (string * int) list =
  let rec find_max acc_max acc_pairs remaining =
    match remaining with
    | [] -> acc_pairs
    | (name, value)::xs ->
        if value > acc_max then
          find_max value ((name, value)::[]) xs
        else if value = acc_max then
          find_max acc_max ((name, value)::acc_pairs) xs
        else
          find_max acc_max acc_pairs xs
  in
  match pairs with
  | [] -> raise (Failure "invalid input to max_int_string_pairs")
  | (x, y)::xs -> find_max y ((x, y)::[]) xs

let rec zom_product (tree : int zom_tree) : int =
  match tree with
  | Zero -> 1
  | One x -> x
  | Many (left, right) -> (zom_product left) * (zom_product right)

let rec zom_square_all (tree : int zom_tree) : int zom_tree =
  match tree with
  | Zero -> Zero
  | One x -> One (x*x)
  | Many (left, right) -> Many(zom_square_all left, zom_square_all right)

let rec zom_max_val (tree : int zom_tree) : int option =
  match tree with
  | Zero -> None
  | One x -> Some x
  | Many (left, right) ->
      match (zom_max_val left, zom_max_val right) with
      | (None, r) -> r
      | (l, None) -> l
      | (Some l, Some r) -> Some (max l r)

let rec zom_depth (tree : 'a zom_tree) : int =
  match tree with
  | Zero -> 0
  | One x -> 1
  | Many (left, right) ->
    1 + max (zom_depth left) (zom_depth right)

let rec zom_path_range (tree : 'a zom_tree) : int * int =
  match tree with
  | Zero -> (0, 0)
  | One _ -> (1, 1)
  | Many (left, right) ->
      let (min_l, max_l) = zom_path_range left in
      let (min_r, max_r) = zom_path_range right in
      (1 + min min_l min_r, 1 + max max_l max_r)