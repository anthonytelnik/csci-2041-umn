module ListSetM : Sets.SetS = struct
  type 'a t = 'a list

  let empty : 'a t = []

  let rec elem (y : 'a) (s : 'a t) : bool =
    match s with
    | [] -> false
    | x :: xs -> if x = y then true else elem y xs

  let rec insert (y : 'a) (s : 'a t) : 'a t =
    match s with
    | [] -> [y]
    | x :: xs -> if x = y then s else x :: insert y xs
end