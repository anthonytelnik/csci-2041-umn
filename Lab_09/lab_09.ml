type 'a t = 'a list

let empty : 'a t = []

let rec elem (x : 'a) (s : 'a t) : bool =
  match s with
  | [] -> false
  | h :: t -> h = x || elem x t

let insert (x : 'a) (s : 'a t) : 'a t =
  if elem x s then s else x :: s