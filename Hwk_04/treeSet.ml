module TreeSetImplM : Sets.TreeSetS = struct
  type 'a t =
    | Empty
    | Fork of 'a t * 'a * 'a t

  let empty : 'a t = Empty

  let rec insert (x : 'a) (t : 'a t) : 'a t =
    match t with
    | Empty -> Fork (Empty, x, Empty)
    | Fork (l, y, r) ->
        if x = y then t
        else if x < y then Fork (insert x l, y, r)
        else Fork (l, y, insert x r)

  let rec elem (x : 'a) (t : 'a t) : bool =
    match t with
    | Empty -> false
    | Fork (l, y, r) ->
        if x = y then true
        else elem x l || elem x r

  let rec min (t : 'a t) : 'a option =
    match t with
    | Empty -> None
    | Fork (Empty, x, _) -> Some x
    | Fork (l, _, _) -> min l

  let rec max (t : 'a t) : 'a option =
    match t with
    | Empty -> None
    | Fork (_, x, Empty) -> Some x
    | Fork (_, _, r) -> max r

  let rec size (t : 'a t) : int =
    match t with
    | Empty -> 0
    | Fork (l, _, r) -> 1 + size l + size r

  let rec height (t : 'a t) : int =
    match t with
    | Empty -> 0
    | Fork (l, _, r) -> 1 + Stdlib.max (height l) (height r)

let rec is_bst (t : 'a t) : bool =
  match t with
  | Empty -> true
  | Fork (l, x, r) ->
      let left_ok =
        match max l with
        | None -> true
        | Some m -> m < x
      in
      let right_ok =
        match min r with
        | None -> true
        | Some m -> m > x
      in
      left_ok && right_ok && is_bst l && is_bst r
end
module TreeSetM : Sets.SetS = TreeSetImplM
