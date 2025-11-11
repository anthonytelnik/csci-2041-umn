# Lab 11: Reasoning about Correctness.

by Anthony Telnik

## Problem 1: Property for `all_true`
### Principle of induction
∀ℓ : 'a list. P(ℓ) holds if
- P([]) holds, and
- (P(ℓ′) ⇒ ∀v. P(v :: ℓ′)) holds.
### Base Case
let l1 = []     
Show that:  
all_true ([] @ l2) = all_true [] && all_true l2
### Proof of base case
all_true ([] @ l2)
= all_true l2                     (by definition of @)  
= true && all_true l2             (since true && x = x)     
= all_true [] && all_true l2      (by definition of all_true)
### Inductive Case
Assume: l1 = y :: ys    
Show that: all_true ((y :: ys) @ l2) = all_true (y :: ys) && all_true l2
### Inductive Hypothesis
all_true (ys @ l2) = all_true ys && all_true l2
### Proof of Inductive Case
all_true ((y :: ys) @ l2)
= all_true (y :: (ys @ l2))             (by definition of @)  
= y && all_true (ys @ l2)               (by definition of all_true)   
= y && (all_true ys && all_true l2)     (by Inductive Hypothesis) 
= (y && all_true ys) && all_true l2     (by associativity of &&)  
= all_true (y :: ys) && all_true l2     (by definition of all_true)   
#### In conclusion
all_true (l1 @ l2) = all_true l1 && all_true l2

## Problem 2: Equality of Recursive and Higher-Order Definitions

### Principle of Induction
∀ℓ : 'a list. P(ℓ) holds if  
P([]) holds, and  
(P(ℓ′) ⇒ ∀v. P(v :: ℓ′)) holds.  

### Base Case
let lst = []  
Show that:  
all_true [] = all_true_fold []

### Proof of Base Case
all_true [] 
= true                                 (by definition of all_true)

all_true_fold [] 
= foldr (&&) [] true                   (by definition of all_true_fold)
= true                                 (by definition of foldr)
 

### Inductive Case
Assume lst = y :: ys  
Show that:   all_true (y :: ys) = all_true_fold (y :: ys)

### Inductive Hypothesis
all_true ys = all_true_fold ys

### Proof of Inductive Case
all_true (y :: ys)  
= y && all_true ys                 (by definition of all_true)  
= y && all_true_fold ys            (by Inductive Hypothesis)  
= y && foldr (&&) ys true         (by definition of all_true_fold)  
= foldr (&&) (y :: ys) true         (by definition of foldr)  
= all_true_fold (y :: ys)  

#### In conclusion
all_true lst = all_true_fold lst