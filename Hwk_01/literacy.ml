let rec first_digit (n : int) : int =
  let n = abs n in
    if n < 10 then n
    else first_digit(n/10)

let rec product_to (n : int) : int =
  if n < 0 then
    raise (Failure "invalid input to product_to")
  else if n = 0 then
    0
  else if n = 1 then
    1
  else
    n * product_to (n - 1)

let is_prime (n : int) : bool =
  if n < 0 then
    raise (Failure "invalid input to is_prime")
  else if n = 0 || n = 1 then
    false
  else
    let rec check_divisor d =
      if d = n then true
      else if n mod d = 0 then false
      else check_divisor (d + 1)
    in
    check_divisor 2

let rec last_digits (nums: int list) : int list =
  match nums with
  | [] -> []
  | x::xs -> (abs x mod 10) :: last_digits xs

let rec all_primes (nums: int list) : int list =
  match nums with
  | [] -> []
  | x::xs -> 
    if is_prime(x) then
      x :: all_primes(xs)
    else 
      all_primes(xs)

let rec sum_pairs (pairs: (int*int) list) : int =
  match pairs with
  | [] -> 0
  | (x, y)::xs -> x + y + sum_pairs xs

let rec max_pairs (pairs: (int*int) list) : int =
  match pairs with
  | [] -> raise (Failure "invalid input to max_pairs")
  | [(x,y)] -> max x y
  | (x,y):: xs ->
    let current_max = max x y in
    max current_max (max_pairs xs)
