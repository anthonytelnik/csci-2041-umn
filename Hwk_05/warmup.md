# Homework 5: Reasoning about Correctness.

by Anthony Telnik

# Problem 1: Show prod (l1 @ l2) = prod l1 * prod l2

### Principle of Induction
For every l, property P(l) holds if:
- `P([])` holds, and
- `P(l') ⇒ P(v :: l')` holds.

### Base Case
Show:
`∀ l2. prod ([] @ l2) = prod [] * prod l2`

#### Proof
prod ([] @ l2)  
= prod l2 (by definition of @)  
= 1 * prod l2 (1 is multiplicative identity)    
= prod [] * prod l2 (by definition of prod) 

### Inductive Case
Show:
`prod ((x :: xs) @ l2) = prod (x :: xs) * prod l2`

#### Inductive Hypothesis
`prod (xs @ l2) = prod xs * prod l2`

#### Proof
prod ((x::xs) @ l2)             
= prod (x :: (xs @ l2)) (definition of @)   
= x * prod (xs @ l2) (definition of prod)   
= x * (prod xs * prod l2) (IH)  
= (x * prod xs) * prod l2 (associativity of *)  
= prod (x::xs) * prod l2 (definition of prod)  

# Problem 2: Prove the Map Fusion Law  
Show: `map f (map g xs) = map (fun x -> f (g x)) xs`

### Principle of Induction
For every `xs`, property holds if:  
- `P([])` holds  
- `P(xs') ⇒ P(hd :: xs')` holds  

### Base Case
Show:
`map f (map g []) = map (fun x -> f (g x)) []`

#### Proof
map f (map g [])    
= map f [] (definition of map)  
= [] (definition of map)    
= map (fun x -> f (g x)) [] (definition of map) 

### Inductive Case
Show:
`map f (map g (hd :: tl)) = map (fun x -> f (g x)) (hd :: tl)`

#### Inductive Hypothesis
`map f (map g tl) = map (fun x -> f (g x)) tl`

#### Proof
map f (map g (hd::tl))  
= map f (g hd :: map g tl) (definition of map)  
= f (g hd) :: map f (map g tl) (definition of map)  
= f (g hd) :: map (fun x -> f (g x)) tl (IH)    
= (fun x -> f (g x)) hd :: map (fun x -> f (g x)) tl    
= map (fun x -> f (g x)) (hd::tl) (definition of map)   

# Problem 3: Products and Custom Append

### Principle of Induction
For every `l1`: P(l1) holds if
- `P([])` holds and
- if `P(l1')` holds then P(hd :: l1') holds

### Base Case
Show:
`prod (app [] l2) = prod [] * prod l2`

#### Proof
prod (app [] l2)    
= prod l2 (definition of app)   
= 1 * prod l2 (multiplicative identity)     
= prod [] * prod l2 (definition of prod)    

### Inductive Case
Show:
`prod (app (hd :: tl) l2) = prod (hd :: tl) * prod l2`

#### Inductive Hypothesis
`prod (app tl l2) = prod tl * prod l2`

#### Proof
prod (app (hd::tl) l2)  
= prod (hd :: app tl l2) (definition of app)    
= hd * prod (app tl l2) (definition of prod)    
= hd * (prod tl * prod l2) (IH)     
= (hd * prod tl) * prod l2 (associativity of *)     
= prod (hd::tl) * prod l2

# Problem 4: Maximum of natural numbers

### Principle of Induction
For every `l1`: P(l1) holds if
- `P([])` holds and
- if `P(l1')` holds then P(n :: l1') holds

### Base Case
Show:
`maximum ([] @ l2) = maxnat (maximum []) (maximum l2)`

#### Proof
maximum ([] @ l2)       
= maximum l2                           (by definition of @)     
= maxnat Zero (maximum l2)             (by property: maxnat Zero n = n)         
= maxnat (maximum []) (maximum l2)     (by definition of maximum)           

### Inductive Case
Show:
`maximum ((n::ns) @ l2) = maxnat (maximum (n::ns)) (maximum l2)`

#### Inductive Hypothesis
`maximum (ns @ l2) = maxnat (maximum ns) (maximum l2)`

#### Proof
maximum ((n::ns) @ l2)  
= maximum (n :: (ns @ l2))             (by definition of @)     
= maxnat n (maximum (ns @ l2))         (by definition of        maximum)        
= maxnat n (maxnat (maximum ns) (maximum l2)) (by inductive hypothesis)         
= maxnat (maxnat n (maximum ns)) (maximum l2) (by associativity of maxnat)          
= maxnat (maximum (n::ns)) (maximum l2) (by definition of maximum)          
