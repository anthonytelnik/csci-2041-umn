# Homework 5: Reasoning about Correctness.

by Anthony Telnik

# Problem 5: Principles of Induction

## Part 1. Principle of induction for `'a tree`

For all `t : 'a tree`, P(t) holds if:

- For any value `v` of type `'a`, `P(Leaf v)` holds, and  
- For any trees `t1`, `t2 : 'a tree` and any value `v` of type `'a`,  
  if `P(t1)` and `P(t2)` hold, then `P(Fork(t1, v, t2))` holds.

## Part 2. Principle of induction for `'a rose_tree`

For all `rt : 'a rose_tree`, P(rt) holds if:

- For any value `v` of type `'a` and any list `lst : 'a rose_tree list`,  
  if for every element `t` in `lst`, P(t) holds, then `P(Rose(v, lst))` holds.

## Part 3. Principle of induction for `'a zom_tree`

For all `zt : 'a zom_tree`, P(zt) holds if:

- `P(Zero)` holds, and  
- For any value `v` of type `'a`, `P(One v)` holds, and  
- For any trees `t1`, `t2 : 'a zom_tree` and any value `v`,  
  if `P(t1)` and `P(t2)` hold, then `P(Many(v, t1, t2))` holds.

# Problem 6: Appending non-empty lists

## Principle of Induction
For every `l1`: P(l1) holds if:

- `P(One v)` holds for any `v`  
- If `P(vs)` holds, then `P(Cons(v, vs))` holds for any `v`

## Base Case
Show:  
`app (app (One v) l2) l3 = app (One v) (app l2 l3)`

### Proof
app (app (One v) l2) l3  
= app (Cons(v, l2)) l3 (by definition of app)  
= Cons(v, app l2 l3) (by definition of app)  
= app (One v) (app l2 l3) (by definition of app)

## Inductive Case
Show:  
`app (app (Cons(v, vs)) l2) l3 = app (Cons(v, vs)) (app l2 l3)`

### Inductive Hypothesis
`app (app vs l2) l3 = app vs (app l2 l3)`

### Proof
app (app (Cons(v, vs)) l2) l3  
= app (Cons(v, app vs l2)) l3 (definition of app)  
= Cons(v, app (app vs l2) l3) (definition of app)  
= Cons(v, app vs (app l2 l3)) (IH)  
= app (Cons(v, vs)) (app l2 l3) (definition of app)

# Problem 7: Reversing non-empty lists

## Principle of Induction
For every `l1`: P(l1) holds if:

- For any value `v`, `P(One v)` holds  
- If `P(t)` holds, then `P(Cons(h, t))` holds

## Base Case
Show:  
`rev (app (One v) l2) = app (rev l2) (rev (One v))`

### Proof
rev (app (One v) l2)  
= rev (Cons(v, l2)) (definition of app)  
= app (rev l2) (One v) (definition of rev)  
= app (rev l2) (rev (One v)) (definition of rev)

## Inductive Case
Show:  
`rev (app (Cons(h, t)) l2) = app (rev l2) (rev (Cons(h, t)))`

### Inductive Hypothesis
`rev (app t l2) = app (rev l2) (rev t)`

### Proof
rev (app (Cons(h, t)) l2)  
= rev (Cons(h, app t l2)) (definition of app)  
= app (rev (app t l2)) (One h) (definition of rev)  
= app (app (rev l2) (rev t)) (One h) (IH)  
= app (rev l2) (app (rev t) (One h)) (associativity from Problem 6)  
= app (rev l2) (rev (Cons(h, t))) (definition of rev)
