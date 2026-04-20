//Exercise 10.1 Do assignment 1 in exam set from June 2018.

type Heap<'a when 'a: equality> =
    | EmptyHP
    | HP of 'a * Heap<'a> * Heap<'a>
//Question 1.1
let ex3 = HP(1,
    HP(2, HP(3, EmptyHP, EmptyHP), 
    HP(5, EmptyHP, EmptyHP)),
    HP(4, EmptyHP, EmptyHP))
//the type of ex3 is Heap<int>.
//The type is monomorphic.
//Heap<'a> is defined with a type parameter 'a, making it generically polymorphic by design.
//However, ex3 is monomorphic, a specific, fully concrete type, because the values inserted into the heap (1, 2, 3, 4, 5) are integer literals.
//The F# type inference system sees these and pins 'a to int, eliminating the type parameter and producing Heap<int>.
//A value is polymorphic only when 'a remains unresolved

let empty = EmptyHP

exception HeapError of string


//Question 1.2
let isEmpty h = 
    match h with
    |EmptyHP -> true
    |HP(_,_,_) -> false 
isEmpty empty


let rec size h = 
    match h with 
    | EmptyHP -> 0
    | HP(_, l, r) -> 1 + size l + size r
size ex3


let rec find h  = 
    match h with 
    |EmptyHP -> 0
    |HP(v, _, _) -> v
find ex3

let rec chkHeapProperty h =
    match h with
    | EmptyHP -> true
    | HP(root, l, r) ->
        let leftOk =
            match l with
            | EmptyHP -> true
            | HP(lVal, _, _) -> root <= lVal
        let rightOk =
            match r with
            | EmptyHP -> true
            | HP(rVal, _, _) -> root <= rVal
        leftOk && rightOk && chkHeapProperty l && chkHeapProperty r
chkHeapProperty ex3

//Question 1.3
//The function map applies f to every value in the heap using pre-order (DFS) traversal — meaning f is applied to the root first, then recursively to the left subtree, then the right subtree.
let rec map f h = 
    match h with 
    |EmptyHP -> EmptyHP
    |HP(root, l, r) -> HP(f root, map f l, map f r)

map ((+)1) ex3

//postorder
let rec mapPost f h = 
    match h with 
    |EmptyHP -> EmptyHP
    |HP(root, l, r) -> 
        let l = mapPost f l //mapPost f l — recursively maps over the left subtree
        let r = mapPost f r //recursively maps over the right subtree
        HP(f root, l, r) //f root - just applies f to the single value at the current node
mapPost ((+)1) ex3

//in-order
let rec mapIn f h = 
    match h with 
    |EmptyHP -> EmptyHP
    |HP(root, l, r) -> 
        let l = mapIn f l
        let root = f root
        let r = mapIn f r
        (HP(root, l, r))
mapIn ((+)1) ex3



//A Min-Heap property requires that Parent is greater or equal to Children.
//To break this, we need a function that reverses the relative order of the values ( making smaller numbers larger).
let f (x: int) = 10 - x
chkHeapProperty (map f ex3) //false

//Question 2.1
let random =
    let rnd = System.Random()
    fun () -> rnd.Next(1,10000)
random 

let genRandoms n =
    Array.init n (fun _ -> random() ) 

genRandoms 4 

//Question 2.2

let split n = 
   let len = List.length n
   let mid = len / 2
   List.splitAt mid n

split [1;2;3;4;5]

let indivisible = function
    |[] -> true
    |[_] -> true
    |_ -> false
indivisible [1;2;3]
indivisible [1]
indivisible []
//another solution
let indivisible2 n =
    List.length n <= 1

indivisible2 [1;2;3]
indivisible2 [1]
indivisible2 []

let rec merge(xs, ys) = 
    match (xs,ys) with
    | [], ys -> ys
    | xs, [] -> xs
    | x::xs, y::ys ->
        if x <= y then x :: merge (xs, y::ys)
        else y :: merge (x::xs, ys)
//Test cases:
//Test 1 — Normal overlapping integers
merge ([1;3;4;5],[1;2;7;9]) 
//Test 2 — One empty list
merge ([],[1;2;7;9])
merge ([1;2;7;9],[])
//Test 3 — Single-element lists
merge ([3], [1])

//Question 2.3
let divideAndConquer split merge indivisible p =
    let rec dc p =
        if indivisible p
        then p
        else
            let (left, right) = split p
            merge (dc left, dc right)
    dc p

divideAndConquer split merge indivisible [22;746;931;975;200]




