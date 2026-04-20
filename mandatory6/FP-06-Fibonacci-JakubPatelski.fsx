//6.1
//The declaration for the abstract syntax for arithmetic expressions follows the grammar:
type aExp = (* Arithmetical expressions *)
    | N of int (* numbers *)
    | V of string (* variables *)
    | Add of aExp * aExp (* addition *)
    | Mul of aExp * aExp (* multiplication *)
    | Sub of aExp * aExp (* subtraction *)

let rec A a s =
    match a with
    | N n -> n
    | V x ->
        match Map.tryFind x s with 
        | Some value -> value
        | None -> failwith "inncorect data"
    | Add(a1, a2) -> A a1 s + A a2 s
    | Mul(a1, a2) -> A a1 s * A a2 s
    | Sub(a1, a2) -> A a1 s - A a2 s;;


//The declaration of the abstract syntax for boolean expressions is defined as follows.
type bExp = (* Boolean expressions *)
    | TT (* true *)
    | FF (* false *)
    | Eq of aExp * aExp (* equality *)
    | Lt of aExp * aExp (* less than *)
    | Neg of bExp (* negation *)
    | Con of bExp * bExp (* conjunction *)

let rec B b s = 
    match b with 
    | TT -> true
    | FF -> false
    | Eq(a1, a2) -> A a1 s = A a2 s
    | Lt(a1, a2) -> A a1 s < A a2 s
    | Neg(b1) -> not (B b1 s)
    | Con(b1, b2) -> B b1 s && B b2 s



//The abstract syntax for the statements are defined as below:
type stm = (* statements *)
    | Ass of string * aExp (* assignment *)
    | Skip
    | Seq of stm * stm (* sequential composition *)
    | ITE of bExp * stm * stm (* if-then-else *)
    | While of bExp * stm (* while *)

let rec C c s = 
    match c with
    | Ass(x,a) -> Map.add x (A a s) s
    | Skip -> s
    | Seq(c1, c2) ->  
                                let s1 = C c1 s
                                C c2 s1 
    | ITE (b, c1, c2) -> 
                                        if B b s
                                        then C c1 s
                                        else C c2 s
    | While(b, c) -> 
                                    if B b s then
                                        let s' = C c s in
                                        C (While (b, c)) s' (* Recurse with updated state *)
                                    else
                                        s

//5 examples:
//1: Simple Arithmetic
let myTree = Add(V "x", Mul(N 3, N 2))
let myState: Map<string,int> = Map.add "x" 10 Map.empty
A myTree myState;;
//2: error
let myTreeError: aExp = V "fail" 
A myTreeError myState
//3: Sequential Composition 
let stmt2 = Seq(Ass("a", N 10), Ass("b", Add(V "a", N 5)))
let state2 = Map.empty
let result2 = C stmt2 state2

//4: Conditional Logic
let stmt3 = ITE(Lt(V "score", N 50), 
                Ass("result", N 0), 
                Ass("result", N 1))
let state3: Map<string,int> = Map.ofList [("score", 75)]
let result3: Map<string,int> = C stmt3 state3
//5: Skip 
let stmt4 = Seq(Ass("found", N 1), Skip)
let state4 = Map.empty
let result4: Map<string,int> = C stmt4 state4
//6.2
//The abstract syntax for the statements are defined as below:
type stmExtended = 
    | Ass of string * aExp
    | Skip
    | Seq of stmExtended * stmExtended
    | ITE of bExp * stmExtended * stmExtended
    | While of bExp * stmExtended
    | IT of bExp * stmExtended
    | RU of bExp * stmExtended
let rec extendedC c s = 
    match c with
    | Ass(x, a) -> 
        Map.add x (A a s) s

    | Skip -> 
        s

    | Seq(c1, c2) ->  
        let s1 = extendedC c1 s
        extendedC c2 s1 

    | ITE(b, c1, c2) -> 
        if B b s then extendedC c1 s else extendedC c2 s

    | While(b, c) -> 
        if B b s then
            let s' = extendedC c s
            extendedC (While(b, c)) s'
        else
            s

    | IT(b, c1) -> 
        if B b s then extendedC c1 s else s
        
    | RU(b, c) -> 
        let s' = extendedC c s
        if B b s' then s' 
        else extendedC (RU(b, c)) s'

let stmt1 = IT(Lt(N 0, V "x"), Ass("y", N 1))
let res1: Map<string,int> = extendedC stmt1 (Map.ofList [("x", 5); ("y", 0)])
extendedC stmt1 res1

//6.3
//To accommodate inc(x), I would refine the interpreter by shifting from value-returning functions to state-transforming functions.
// 1. Redefine Return Types: Change A and B to return a tuple: (result * state). Evaluation now produces both a value and the "new world" resulting from side effects.
// 2. State Threading: In compound expressions like Add(a1, a2), you must pass the state returned by a1 into the evaluator for a2. This ensures that if a1 contains inc(x), the updated x is visible when a2 is evaluated.
// 3. Implement inc(x) Logic: The evaluator for inc(x) will look up x, add 1, and return that new integer along with a Map where x has been updated