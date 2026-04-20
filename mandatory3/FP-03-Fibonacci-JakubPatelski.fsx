//Exercise 3.1 Solve HR, exercise 2.10
let test(c: bool,e) = if c then e else 0
//1.What is the type of test?
//answer: type of test is: bool * int -> int
//2.What is the result of evaluating test(false, fact(-1))?
let rec fact  = function 
    | 0 -> 1
    | n -> n * fact(n-1)

test(false, fact(-1))
// Even though the condition c is false, OCaml uses eager evaluation. This means:
// The program attempts to evaluate the arguments before passing them to the function.
// It looks at fact(-1).
// Inside fact, -1 does not match 0, so it calls fact(-2), then fact(-3), and so on.
// Because the value never reaches 0, the recursion never terminates.
//the call crashes, because computer has a limited amount of memory set aside for the Call Stack.

//3.Compare this with the result of evaluating

let rec fact2 n = 
    if false then fact(n-1) else 0
//this method call will return 0, because argument is false  it skips then branch and jump to else and return 0
test(false, fact2(-1))
//Exercise 3.2 Solve HR, exercise 2.13
let curry f x y = f(x,y)
let uncurry g (x,y ) = g x y

//Exercise 3.3 

let rec downTo n =
    if n = 0 then [] else n :: downTo(n-1)

downTo 10

let rec downTo2 n = 
    match n with 
    | 0 -> []
    | _ -> n :: downTo2(n-1)

downTo2 10

//Exercise 3.4 
let rec removeOddIdx = function
    | [] -> []
    | [x] -> [x]
    | x :: _ :: xs -> x::removeOddIdx xs
removeOddIdx [1; 2; 3; 4; 5; 6; 7]
removeOddIdx ([]: int list) 

//alternative 3.4
let rec removeOdd (list: int list) = 
    match list with 
    |[] -> []
    |[x] -> [x]
    |x :: _ :: xs -> x::removeOdd(xs)

removeOdd [1; 2; 3; 4; 5; 6; 7]

//3.5
let rec combinePair = function
    |[] -> []
    |[x] -> []
    |x :: xx :: xs -> (x,xx) :: combinePair xs
combinePair [1; 2; 3; 4; 5; 6; 7]

//Exercise 3.6 Solve HR, exercise 3.2.
//addition
let ( +++ ) (pence1, shillings1, pound1) (pence2, shillings2, pound2) = 
    let totalPence = pence1 + pence2
    let totalShillings = shillings1 + shillings2 + (totalPence /12)
    let totalPounds = pound1 + pound2 + (totalShillings/20)
    (totalPounds, totalShillings % 20, totalPence % 12)

let amount1 = (10, 15, 1) 
let amount2 = (5, 10, 2) 

let result: int * int * int = amount1 +++ amount2

//substract
let (---) (pence1, shilling1, pound1) (pence2, shilling2, pound2) =
    let diff = (pence1 + shilling1 * 12 + pound1 * 240) - (pence2 + shilling2 * 12 + pound2 * 240)
    diff % 12, diff / 12 % 20, diff / 240
let result2 = (2, 3, 1) --- (1, 1, 0)

//Exercise 3.7 Solve HR, exercise 3.3.
//1
let ( .+ )  (a,b) (c,d) = (a + c, b + d)
let sum = ( .+ ) (5, 4)(3, 2)
let ( .* ) (a,b)(c,d)  = (a*c - b*d, b*c + a*d)
let product: int * int =  ( .* ) (5,4)(3,2)
//2
let ( ~- ) (a,b) = (-a, -b)
let negation: int * int = (~-) (10,5)

let ( .- ) (a,b) (c, d) = (a - c, b - d)
let (/.) (a, b) (c, d) =
    let denominator = c * c + d * d
    if denominator = 0.0 then
        failwith "denominator cannot be 0"
    else
        ( (a * c + b * d) / denominator,
          (b * c - a * d) / denominator )


//Exercise 3.8 Solve HR, exercise 4.4
let rec altsum = function
    | [] -> 0
    | x::xs -> x - altsum(xs)
altsum [2; -1; 3]
altsum [10]