//Exercise 7.1 HR exercise 6.2
type Fexpr = 
    | Const of float
    | X
    | Add of Fexpr * Fexpr
    | Sub of Fexpr * Fexpr
    | Mul of Fexpr * Fexpr
    | Div of Fexpr * Fexpr
    | Sin of Fexpr
    | Cos of Fexpr
    | Log of Fexpr
    | Exp of Fexpr

let rec postfix expr =
    match expr with
    | Const f-> string f
    | X -> "x"
    | Add(e1, e2) -> postfix e1 + " " + postfix e2 + " +"
    | Sub(e1, e2) -> postfix e1 + " " + postfix e2 + " -"
    | Mul(e1, e2) -> postfix e1 + " " + postfix e2 + " *"
    | Div(e1, e2) -> postfix e1 + " " + postfix e2 + " /"
    | Sin e -> postfix e + " sin"
    | Cos e -> postfix e + " cos"
    | Log e -> postfix e + " log"
    | Exp e -> postfix e + " exp"

postfix (Add(X, Const 7.0))

//Exercise 7.2 HR exercise 6.8
type Instruction = | ADD | SUB | MULT | DIV | SIN
                   | COS | LOG | EXP | PUSH of float

type Stack = float list

//1
let intpInstr (stack: Stack) (instr: Instruction) : Stack =
    match instr, stack with
    | ADD, a::b::rest -> (b + a) :: rest
    | SUB, a::b::rest -> (b - a) :: rest
    | MULT, a::b::rest -> (b * a) :: rest
    | DIV, a::b::rest -> (b / a) :: rest
    | SIN, a::rest -> sin a :: rest
    | COS, a::rest -> cos a :: rest
    | LOG, a::rest -> log a :: rest
    | EXP, a::rest -> exp a :: rest
    // PUSH: add r to the top of the stack
    | PUSH r, _ -> r :: stack
    | _ -> failwith "Stack underflow"

//2
let intpProg (prog: Instruction list) : float =
    let finalStack = List.fold intpInstr [] prog
    match finalStack with
    | result :: _ -> result
    | [] -> failwith "Empty stack after execution"

//3
let rec trans (fe: Fexpr) (x: float) : Instruction list =
    match fe with
    | Const f -> [PUSH f]
    | X -> [PUSH x]
    | Add(e1, e2) -> trans e1 x @ trans e2 x @ [ADD]
    | Sub(e1, e2) -> trans e1 x @ trans e2 x @ [SUB]
    | Mul(e1, e2) -> trans e1 x @ trans e2 x @ [MULT]
    | Div(e1, e2) -> trans e1 x @ trans e2 x @ [DIV]
    | Sin e -> trans e x @ [SIN]
    | Cos e -> trans e x @ [COS]
    | Log e -> trans e x @ [LOG]
    | Exp e -> trans e x @ [EXP]

let expr = Mul(Add(X, Const 7.0), Sub(X, Const 5.0))
trans expr 3.0


//Exercise 7.3 HR exercise 7.2
module ComplexNumbers =
    
    // The type definition
    type Complex = C of float * float

    // Constructor
    let make (a, b) = C(a, b)

    let ( +. ) (C(a, b)) (C(c, d)) = C(a + c, b + d)


    let ( -. ) (C(a, b)) (C(c, d)) = C(a - c, b - d)

    let ( *. ) (C(a, b)) (C(c, d)) = C(a * c - b * d, b * c + a * d)

    let ( /. ) (C(a, b)) (C(c, d)) =
        let denom = (c * c) + (d * d)
        let realPart = (a * c + b * d) / denom
        let imagPart = (b * c - a * d) / denom
        C(realPart, imagPart)

    // Unary negation
    let ( ~-. ) (C(a, b)) = C(-a, -b)


open ComplexNumbers

let a = make(1.0, 2.0)
let b = make(3.0, 4.0)

let sum = a +. b 
let product = a *. b
let quotient = a /. b
