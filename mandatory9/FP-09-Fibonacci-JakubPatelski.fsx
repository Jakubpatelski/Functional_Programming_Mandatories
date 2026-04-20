//Exercise 9.1 HR exercise 9.8.
type BinTree<'a> = 
    | Leaf
    | Node of BinTree<'a> * 'a * BinTree<'a>;;

//the inner call countA (acc + 1) left has to complete before it can call the outer countA (... ) right
//A tail call is when the function returns the result of the recursive call directly, with nothing left to do afterward.
let rec countA acc tree = 
    match tree with
    |Leaf -> acc
    |Node(left, _, right) -> 
    countA (countA(acc+1) left ) right

let t = Node(Node(Leaf, 1, Leaf),2, Node(Leaf, 3, Leaf))
countA 0 t
//Exercise 9.2 HR exercise 9.9.
//The recursive call to countAC is the last thing that happens in the function.
let rec countAC t acc c =
    match t with
    | Leaf -> c acc
    | Node(left, _, right) ->
        countAC left (acc + 1) (fun a1 ->
            countAC right a1 c)
countAC t 0 id

//Exercise 9.3 HR exercise 9.10.
let rec bigListK n k =
    if n=0 then k []
    else bigListK (n-1) (fun res -> 1::k(res))

bigListK 10 id
bigListK 1300000 id 
// Analyze of problem.
//fun res -> 1 :: k(res)
//Each recursive step wraps the previous continuation inside a new lambda, This builds up a chain of 130,000 nested functions before actually producing the list.
////Why it causes a stack overflow?
//F# does not optimize nested lambda applications into the stack:
//Each call creates a new function (fun res -> 1 :: k(res)) on the heap, but the execution of these lambdas happens after recursion unwinds.
//When you finally start building the list, you have 1300000 nested lambdas waiting to execute, which uses the stack.
//The stack can’t hold 130,000 frames -> stack overflow
//This is why bigListK 130000 id overflows the stack.

//How to fix it? tail recursion!
let bigList n =
    let rec loop i acc =
        if i = 0 then acc
        else loop (i - 1) (1 :: acc)
    loop n []
bigList 130000000

//Exercise 9.4 HR exercise 9.11.
//this is not tail-recursive
let rec leftTree n =
    if n < 0 then Leaf
    else Node(leftTree (n-1), n, Leaf)
//tail-recursive//aux is the name of the function that keeps calling itself recursively
let leftree2 n = 
    let rec aux n acc = 
        if n < 0 then acc
        else aux(n-1) (Node(acc, n, Leaf))
    aux n Leaf
leftree2 10
let rec rightTree n =
    if n < 0 then Leaf
    else Node(Leaf, n, rightTree (n-1))
rightTree 3
//tail-recusrive rightSide
let rightTree2 n = 
    let rec aux n acc = 
        if n < 0 then acc
        else aux(n-1) (Node(Leaf, n, acc))
    aux n Leaf
rightTree2 10

//stack limits with non-tail-recursive counting
let rec count = function
    | Leaf -> 0
    | Node(tl,n,tr) -> count tl + count tr + 1;;
let rec countC t c =
    match t with
    | Leaf -> c 0
    | Node(tl,n,tr) ->
    countC tl (fun vl -> countC tr (fun vr -> c(vl+vr+1)));;
let bigLeft = leftTree 10000
let bigRight = rightTree 10000

// May cause stack overflow
countA 0 bigLeft
countA 0 bigRight
count bigLeft
count bigRight

//Test tail-recursive counting performance
countAC bigLeft 0 id  // works fine
countAC bigRight 0 id // works fine

countC bigLeft id     // works fine
countC bigRight id    // works fine


//Exercise 9.5 HR exercise 11.1.
let odd n =  
    Seq.initInfinite id
    |> Seq.filter (fun x -> x % 2 <> 0)
    |> Seq.take n
    |> Seq.toList
odd 10

let oddSequence = 
    Seq.initInfinite (fun i -> 2 * i + 1)
oddSequence
//Exercise 9.6 HR exercise 11.2.
let factorials n =
    Seq.initInfinite (fun n ->
        let rec fact m =
            if m = 0 then 1 else m * fact (m-1)
        fact n
    )
    |> Seq.take n
    // |> Seq.toList

factorials 6

//infinite sequence of odd numbers
Seq.initInfinite (fun i -> 2 * i + 1)

//proper sequence
let factorialsSeq  =
    Seq.initInfinite (fun i ->
        let rec fact m =
            if m = 0 then 1 else m * fact (m-1)
        fact i
    )

factorialsSeq