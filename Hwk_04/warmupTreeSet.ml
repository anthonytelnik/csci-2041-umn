module TreeSetM : Sets.SetS = struct
  type 'a t =
    | Empty
    | Fork of 'a t * 'a * 'a t

  let empty : 'a t = Empty

  let rec elem (y : 'a) (t : 'a t) : bool =
    match t with
    | Empty -> false
    | Fork (left, x, right) ->
        if y = x then true
        else if y < x then elem y left
        else elem y right

  let rec insert (y : 'a) (t : 'a t) : 'a t =
    match t with
    | Empty -> Fork (Empty, y, Empty)
    | Fork (left, x, right) ->
        if y = x then t
        else if y < x then Fork (insert y left, x, right)
        else Fork (left, x, insert y right)
end
