let is_cube (n:int) : bool =
  let rec increment(i:int) : bool =
    if i*i*i = n then true
    else if i*i*i > n then false
    else
    increment(i+1)
  in increment(0)

let rec cube_all (nums: int list) : int list =
  match nums with
  | [] -> []
  | n::ns -> n*n*n ::
    cube_all(ns)

let rec all_cubes (nums: int list) : int list =
  match nums with
  | [] -> []
  | n::ns -> if is_cube(n)
            then n::all_cubes(ns)
            else all_cubes(ns)

let rec product_of_cubes(nums: int list) : int =
  match nums with
  | [] -> 1
  | n::ns -> (n*n*n) * product_of_cubes(ns)