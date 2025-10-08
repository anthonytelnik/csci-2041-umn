type 'a tree = Empty
             | Fork of 'a tree * 'a * 'a tree

let eqf (f1 : float) (f2 : float) : bool =
  Float.abs (f1 -. f2) < 0.01
  
let rec sum (tree : float tree) : float =
  match tree with
  | Empty -> 0.0
  | Fork(l,v,r) ->
    (sum l) +. v +. (sum r)

let rec height (tree : 'a tree) : int =
  match tree with
  | Empty -> 0
  | Fork(l,_,r) ->
    1 + max (height l) (height r)

let rec char_count (tree : string tree) : int =
  match tree with
  | Empty -> 0
  | Fork(l,v,r) ->
    (char_count l) + String.length(v) + (char_count r)

let rec perfectly_balanced (tree : 'a tree) : bool =
  match tree with
  | Empty -> true
  | Fork (l, _, r) ->
      height l = height r &&
      perfectly_balanced l &&
      perfectly_balanced r