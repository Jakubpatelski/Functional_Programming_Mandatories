//2.1
let dup a:string=  a +  a;
dup "Hi "

//2.2
let rec dupn s = function 
    |0-> ""
    |n -> s + dupn s (n-1)

dupn "HI " 5

//2.3
let rec timediff(h1,m1) (h2, m2) = 
        let totalMin1 = (h1 * 60) + m1
        let totalMIn2 = (h2 * 60) + m2
        totalMIn2 - totalMin1
         
timediff (12,34) (11,35)

//2.4
let  minutes (a, b)=  (a * 60) + b
minutes(14, 24)

//Exercise 2.5 Solve HR, exercise 2.2
let rec pow = function
    | (_, 0) -> ""
    | (s, n) -> s + pow (s, n - 1)
pow("F#", 5)

//Exercise 2.6 Solve HR, exercise 2.8
let rec bin n k =
    if n = k || k = 0 then 
        1
    else
        bin(n-1)(k-1) + bin(n-1) k

bin 5 2

//Exercise 2.7 Solve HR, exercise 2.9
let rec f = function
    | (0,y) -> y
    | (x,y) -> f(x-1, x*y)
f(2,3)
//1. Determine the type of f. 
//Answer: int * int -> n
//2.For which arguments does the evaluation of f terminate?
//Answer: function f will terminate for x = 0;
//3. Write the evaluation steps for f(2,3)
//Answer: f(2, 3), f(1, 6) f (0,6) return 6
//4
//Answer: f(x, y) is a function that takes two independent inputs (x and y) and produces one output.



