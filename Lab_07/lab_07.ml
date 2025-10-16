type 'a ltree = Leaf of 'a
              | Fork of 'a ltree * 'a ltree

let squared_list list =
  List.map (fun x -> x * x) list

let list_evens list =
  List.filter (fun x -> x mod 2 = 0) list

let list_product list =
  List.fold_right (fun acc x -> acc * x) list 1

let rec ltree_reduce f_leaf f_fork tree =
  match tree with
  | Leaf v -> f_leaf v
  | Fork (l, r) -> f_fork (ltree_reduce f_leaf f_fork l) (ltree_reduce f_leaf f_fork r)

let ltree_map f t =
  ltree_reduce
    (fun v -> Leaf (f v))
    (fun l r -> Fork (l, r))
    t

let squared_ltree t =
  ltree_map (fun x -> x * x) t

let ltree_product t =
  ltree_reduce (fun v -> v) (fun l r -> l * r) t