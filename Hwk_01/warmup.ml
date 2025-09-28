let dec (x : int) : int =
  x - 1

let cube (x : int) : int =
  x * x * x

let last_digit (x : int) : int =
  abs x mod 10

let rec sum (ints: int list) : int =
  match ints with
  | [] -> 0
  | n::ns -> n + sum ns

let rec product (ints: int list) : int =
  match ints with
  | [] -> 1
  | n::ns -> n * product ns

let rec all_odds (ints: int list) : int list =
  match ints with
  | [] -> []
  | n::ns -> if n mod 2 = 1
    then n :: all_odds ns
    else all_odds ns

let rec square_all (ints : int list) : int list =
  match ints with
  | [] -> []
  | n :: ns -> (n * n) :: square_all ns