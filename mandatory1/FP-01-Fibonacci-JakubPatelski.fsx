2.//1.1
let sqr x = x * x

//1.2
let pow x n = System.Math.Pow(x, n)

//1.3 Solve HR, exercise 1.1
let g n = n + 4

//1.4 Solve HR, exercise 1.2
let h (x: float) y = System.Math.Sqrt(x ** 2.0 + y ** 2.0)

//1.5 Solve HR, exercise 1.4
let rec f = function 
    |0 -> 0
    |n -> n + f(n-1)

f 4

//1.6 Solve HR, exercise 1.5
let rec fibonacci = function
    |0 -> 0
    |1 -> 1
    |n -> fibonacci(n-1) + fibonacci(n-2)

fibonacci 4

//1.7 Solve HR, exercise 1.6
let rec sum  = function
    |(m, 0) -> m
    |(m, n) -> (m + n) + sum(m, n-1)

sum(5,3)

//Exercise 1.8 Solve HR, exercise 1.7
let rec fact = function
    | 0 -> 1
    | n -> n * fact(n-1)

let rec power = function
    | (_,0) -> 1.0 
    | (x,n) -> x * power(x,n-1)

power(2,2)

(System.Math.PI, fact -1) //float * int
fact(fact 4) // int
power(System.Math.PI, fact 2) // float
(power, fact) // (float * int -> float) * (int -> int)

//Exercise 1.9 Solve HR, exercise 1.8
let a = 5;; // environment: a -> 5, val a: int = 5

//named it function as f2 exists
let f2 (a: int) = a + 1;; //  environment: f2 -> function with parameter a, body: a + 1, val f: a: int -> int 

//named it g2 as function g exists
let g2 (b: int) = (f2 b) + a;; // //  environment: g2 -> function with parameter b, body: (f2 b) + a (where a refers to the global a = 5)

g2 3 // evlautes to 9, as g2 calls f2 with 3 and f2 return 4(3+1),then 5 is added to global a which evaluates to 4 + 5 = 9
f2 3 //evlautes to 4


//Euclid’s algorithm
let rec gcd = function
    |(0, n) -> n
    |(m,n) -> gcd(n % m,m)

gcd(10, 45)


let main(param: string[]) =
    printf "Hello %s\n" param.[0]
    0;;