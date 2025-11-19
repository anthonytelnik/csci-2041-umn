# Homework 5: Reasoning about Correctness.

by Anthony Telnik

# Problem 8: A property over list-based sets
```ocaml
module ListSetM : Sets.SetS = struct
  type 'a t = 'a list

  let empty : 'a t = []

  let rec elem y s =
    match s with
    | [] -> false
    | x :: xs -> if x = y then true else elem y xs

  let rec insert y s =
    match s with
    | [] -> [y]
    | x :: xs -> if x = y then s else x :: insert y xs
end
```

### Principle of induction
For every set s: P(s) holds if  
- `P([])` holds and  
- if `P(s')` holds then `P(x :: s')` holds (for any x not already in s')

### Base case
`elem e (insert e []) = true`

### Proof
elem e (insert e [])  
= elem e [e]  
= if e = e then true else elem e []  
= true

### Inductive case
For any set `x::xs` where x ≠ e:  
`elem e (insert e (x::xs)) = true`

#### Inductive hypothesis
`elem e (insert e xs) = true`

#### Proof
elem e (insert e (x::xs))  
= elem e (x :: insert e xs)  
= if x = e then true else elem e (insert e xs)  
= elem e (insert e xs)  
= true

# Problem 9: A property over tree-based sets
```ocaml
module TreeSetImplM : Sets.TreeSetS = struct
  type 'a t = 
    | Empty
    | Fork of 'a t * 'a * 'a t

  let empty = Empty

  let rec insert x t =
    match t with
    | Empty -> Fork (Empty, x, Empty)
    | Fork (l, y, r) ->
        if x = y then t
        else if x < y then Fork (insert x l, y, r)
        else Fork (l, y, insert x r)

  let rec elem x t =
    match t with
    | Empty -> false
    | Fork (l, y, r) ->
        x = y || elem x l || elem x r
end
```

### Principle of induction
For every tree t: P(t) holds if  
- `P(Empty)` holds and  
- if `P(left)` and `P(right)` hold then `P(Fork(left, y, right))` holds

### Base case
`elem e (insert e Empty) = true`

### Proof
elem e (insert e Empty)  
= elem e (Fork(Empty, e, Empty))  
= e = e || elem e Empty || elem e Empty  
= true

### Inductive case
For any tree `Fork(left, y, right)`:
`elem e (insert e (Fork(left, y, right))) = true`

### Inductive hypothesis
`elem e (insert e left) = true` and  
`elem e (insert e right) = true`

### Proof
#### Case 1: e = y
elem e (insert e (Fork(left, y, right)))    
= elem y (insert y (Fork(left, y, right)))  
= elem y (Fork(left, y, right))                (by definition of insert: e = y)     
= y = y || elem y left || elem y right         (by definition of elem)      
= true || elem y left || elem y right          (by reflexivity)     
= true                                         (by boolean algebra)    

#### Case 2: e < y

elem e (insert e (Fork(left, y, right)))    
= elem e (Fork(insert e left, y, right))       (by definition of insert: e < y)     
= e = y || elem e (insert e left) || elem e right     (by definition of elem)       
= false || elem e (insert e left) || elem e right     (since e < y implies e ≠ y)       
= elem e (insert e left) || elem e right        (by boolean algebra)        
= true || elem e right                          (by inductive hypothesis)       
= true                                          (by boolean algebra)        

#### Case 3: e > y
elem e (insert e (Fork(left, y, right)))        
= elem e (Fork(left, y, insert e right))       (by definition of insert: e > y)     
= e = y || elem e left || elem e (insert e right)      (by definition of elem)      
= false || elem e left || elem e (insert e right)      (since e > y implies e ≠ y)      
= elem e left || elem e (insert e right)        (by boolean algebra)        
= elem e left || true                           (by inductive hypothesis)       
= true                                          (by boolean algebra)        
