type fraction = int * int
type point = float * float
type triangle = point * point * point

let mul ((n1, d1) : fraction) ((n2, d2) : fraction) : fraction =
  (n1*n2, d1*d2)

let sub ((n1, d1) : fraction) ((n2, d2) : fraction) : fraction =
  (n1*d2 - d1*n2, d1*d2)

let div ((n1, d1) : fraction) ((n2, d2) : fraction) : fraction =
  (n1*d2, d1*n2)

let rec gcd ((n1, d1) : fraction) : int =
  if d1 = 0
    then abs n1
  else
    gcd(d1, n1 mod d1)


let simplify ((n1, d1) : fraction) : fraction =
  let g = gcd(n1, d1) in
  (n1/g, d1/g)

let rec compute_lengths(strings: string list) : (string * int) list =
  match strings with
  | [] -> []
  | n::ns -> (n, String.length n) :: compute_lengths ns

let rec make_strings (pairs : (char * int) list) : string list =
  match pairs with
  | [] -> []
  | (n, nn)::ns -> String.make nn n :: make_strings ns

let distance ((x1, y1) : point) ((x2, y2) : point) : float =
  Float.sqrt (((x2 -. x1) ** 2.) +. ((y2 -. y1) ** 2.))

let perimeter ((p1, p2, p3) : point * point * point) : float =
  distance p1 p2 +. distance p2 p3 +. distance p3 p1

let rec triangle_perimeters (tris: (point * point * point) list) : float list =
  match tris with
  | [] -> []
  | t :: ts -> perimeter t :: triangle_perimeters ts

let eqf (f1 : float) (f2 : float) : bool =
  Float.abs (f1 -. f2) < 0.01