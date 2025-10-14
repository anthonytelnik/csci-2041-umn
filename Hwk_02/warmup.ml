type 'a lb_tree = Leaf of 'a
                | Branch of 'a lb_tree * 'a * 'a lb_tree


let lb_t1 = Leaf 4
let lb_t2 = Branch (Leaf 2, 3, Leaf 4)
let lb_t3 = Branch (Branch (Leaf 1, 4, Leaf 2),
                    5,
                    Branch (Branch (Leaf 2, 1, Leaf 3),
                            3,
                            Leaf 1)
              )
let lb_t4 = Branch (Branch (Branch (Leaf 2, 2, Leaf 3),
                            3,
                            Leaf 6),
                    5,
                    Branch (Leaf 9, 4, Leaf 5)
              )

let rec lb_product (tree : int lb_tree) : int =
        match tree with
        | Leaf x -> x
        | Branch (left, x, right) -> 
                (lb_product left) * x * (lb_product right)

let rec lb_square_all (tree : int lb_tree) : int lb_tree = 
        match tree with
        | Leaf x -> Leaf (x*x)
        | Branch (left, x, right) ->
                Branch(lb_square_all left, x*x, lb_square_all right)

let rec lb_max_val (tree : int lb_tree) : int =
        match tree with
        | Leaf x -> x
        | Branch (left, x, right) ->
                max x (max (lb_max_val left) (lb_max_val right))

let rec lb_depth (tree : 'a lb_tree) : int =
        match tree with
        | Leaf _ -> 1
        | Branch (left, _, right) ->
                1 + max(lb_depth left) (lb_depth right)

let rec lb_path_range (tree : 'a lb_tree) : int * int =
        match tree with
        | Leaf _ -> (1, 1)
        | Branch (left, _, right) ->
                let (min_left, max_left) = lb_path_range left in
                let (min_right, max_right) = lb_path_range right in
                (1 + min min_left min_right, 1 + max max_left max_right)
