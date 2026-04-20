//Exercise 8.1 HR exercise 9.1
let xs = [1;2];;

let rec g = function
  | 0 -> xs
  | n -> 
      let ys = n :: g (n - 1)
      List.rev ys                     
g 2

// Before any call, heap setup for xs
xs = [1;2]

// --- STACK OPERATIONS ---
// push g(2)
// → evaluates n = 2
// → needs g(1)

// push g(1)
// → evaluates n = 1
// → needs g(0)

// push g(0)
// → returns xs = [1;2]
// pop g(0)

// --- HEAP ALLOCATIONS ---

// Back to g(1):
// ys1 = 1 :: [1;2]        // allocates [1;1;2]
// res1 = List.rev ys1     // allocates [2;1;1]
// pop g(1)

// Back to g(2):
// ys2 = 2 :: [2;1;1]      // allocates [2;2;1;1]
// res2 = List.rev ys2     // allocates [1;1;2;2]
// pop g(2)

// Final result:
[1;1;2;2]

// FINAL HEAP CONTENT 

// xs   = [1;2]
// ys1  = [1;1;2]
// res1 = [2;1;1]
// ys2  = [2;2;1;1]
// res2 = [1;1;2;2]

//Exercise 8.2 HR exercise 9.3.
let sum (m, n) =
  let rec aux acc = function
    | (m, 0) -> acc + m
    | (m, n) -> aux (acc + m + n) (m, n - 1)
  aux 0 (m, n)
sum(5,3)

//Exercise 8.3 HR exercise 9.4
let length xs =
    let rec aux (xs, acc) =
        match xs with
        | [] -> acc
        | _::tail -> aux (tail, acc + 1)
    aux (xs, 0)
length [];;
length [1;2;3]
//Exercise 8.4 HR exercise 9.6.
let factC n =
    let rec aux n cont =
        match n with
        | 0 -> cont 1
        | _ -> aux (n - 1) (fun res -> cont (n * res))
    aux n (fun x -> x)
factC 5
//Runtime comparison:
//both run in O(n) time
//However:
//continuation version creates many function closures
//tail-recursive version is more efficient in practice

//Exercise 8.5 HR exercise 8.6.
// Tail-recursive Fibonacci (functional replacement for while-loop)
let fib n =
    let rec aux n a b =
        match n with
        | 0 -> a
        | _ -> aux (n - 1) b (a + b)
    aux n 0 1
fib 6

//Exercise 8.6 HR exercise 9.7.
//1. Accumulator version (fibA)// fibA n n1 n2 = Fn, where n1 = F(n-1) and n2 = F(n-2)
let rec fibA n n1 n2 =
    match n with
    | 0 -> n2
    | 1 -> n1
    | _ -> fibA (n - 1) (n1 + n2) n1
fibA 6 1 0 
//2. Continuation-based version
let rec fibC n cont =
    match n with
    | 0 -> cont 0
    | 1 -> cont 1
    | _ ->
        fibC (n - 1) (fun v1 ->
        fibC (n - 2) (fun v2 ->
        cont (v1 + v2)))
fibC 6 (fun x -> x) 

//The functions fib and fibA are tail-recursive and run in O(n) time using constant stack space.
//The continuation-based function fibC follows the mathematical definition of Fibonacci numbers
//and runs in exponential time O(2^n), since it recomputes values multiple times.
//Therefore, fib and fibA are much more efficient than fibC.