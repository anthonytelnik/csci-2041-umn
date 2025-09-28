let is_prime_faster(n : int) : bool =
    if n < 0 then
        raise (Failure "invalid input to is_prime")
    else if n = 0 || n = 1 then
        false
    else
        let rec check_divisor d =
            if d * d > n then true
            else if n mod d = 0 then false
            else check_divisor (d+1)
        in
        check_divisor 2

let rec big_squares(nums: int list) : int list =
    match nums with
    | [] -> []
    | x::xs -> if (x*x) >= 50 
        then
        (x*x) :: big_squares(xs)
        else
        big_squares(xs)

let rec sum_of_squares (nums : int list) : int =
    match nums with
    | [] -> 0
    | x::xs -> (x*x) + sum_of_squares(xs)

let rec product_of_primes (nums : int list) : int =
    match nums with
    | [] -> 1
    | x::xs ->
        if is_prime_faster x then
            x * product_of_primes xs
        else
            product_of_primes xs

let rec max_int_string_pairs (pairs : (string * int) list) : (string * int) list =
    match pairs with
    | [] -> raise (Failure "invalid input to max_int_string_pairs")
    | [x] -> [x]
    | (x, y)::xs ->
        let xs_max = max_int_string_pairs xs in
        match xs_max with
        | [] -> [(x, y)]
        | (_, max_y)::_ ->
            if y > max_y then [(x, y)]
            else if y = max_y then xs_max @ [(x, y)]
            else xs_max