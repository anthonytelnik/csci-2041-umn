module TreeSetImplM : Sets.TreeSetS = struct
  type 'a t = 
    | Empty
    | Fork of 'a t * 'a * 'a t

  let empty = Empty

  let rec insert x t =
    match t with
    | Empty -> Fork (Empty, x, Empty)
    | Fork (l, y, r) ->
        if x = y then t
        else if x < y then Fork (insert x l, y, r)
        else Fork (l, y, insert x r)

  let rec elem x t =
    match t with
    | Empty -> false
    | Fork (l, y, r) ->
        x = y || elem x l || elem x r

  let rec min t =
    match t with
    | Empty -> None
    | Fork (Empty, x, _) -> Some x
    | Fork (l, _, _) -> min l

  let rec max t =
    match t with
    | Empty -> None
    | Fork (_, x, Empty) -> Some x
    | Fork (_, _, r) -> max r

  let rec size t =
    match t with
    | Empty -> 0
    | Fork (l, _, r) -> 1 + size l + size r

  let rec height t =
    match t with
    | Empty -> 0
    | Fork (l, _, r) -> 1 + Stdlib.max (height l) (height r)

  let rec is_bst t =
    let rec aux t min_opt max_opt =
      match t with
      | Empty -> true
      | Fork (l, x, r) ->
          let valid_min = match min_opt with None -> true | Some m -> x > m in
          let valid_max = match max_opt with None -> true | Some m -> x < m in
          valid_min && valid_max &&
          aux l min_opt (Some x) && aux r (Some x) max_opt
    in
    aux t None None
end
module TreeSetM : Sets.SetS = TreeSetImplM