//Exercise 4.1
let explode (s:string) = 
    s.ToCharArray() |> List.ofArray
    
explode("Test")

let rec explode2 s = 
    if s = "" then []
    else 
        let head = s.[0]
        let tail = s.Remove(0,1)
        head :: explode2 tail


explode2 "test"

//Exercise 4.2

//string c takes the character 's' and turns it into a one-letter string "s"
let rec implode (ch: char list) : string =   
    List.foldBack (fun c  acc-> (string c) + acc) ch ""

implode ['g'; 'o'; 'a'; 'l']




let rec implodeRev (ch: char list) : string =
    List.fold (fun acc c -> string c + acc) "" ch

implodeRev ['g'; 'o'; 'a'; 'l']

//same but diffrent approach
let implodeRev2 (ch: char list) : string =
    ch
    |> List.rev
    |>Array.ofList
    |>System.String

implodeRev2 ['g'; 'o'; 'a'; 'l']

//Exercise 4.3
let toUpper (s:string) = s.ToUpper()
toUpper "test"

let toUpper1 = explode >> List.map System.Char.ToUpper >> implode
toUpper1 "test"

let toUpper2 s = s |> explode |> List.map System.Char.ToUpper |> implode
toUpper2 "test"

let toUpper2Backward = implode << List.map System.Char.ToUpper << explode
toUpper2Backward "test"


//4.4 //List.rev reverse list[1;2;3;4] -> [3;4;2;1]
let palidrom (s) : bool =
    let check = explode s
    //compare check with revered check
    check = List.rev check

palidrom ("bob")
palidrom ("jakub")

//4.5
let rec ack (m, n)  = 
    match (m,n) with
    |(m,n) when m < 0 || n < 0 -> failwith "inputs mmust be non-negative"
    |(0,n) -> n + 1
    |(m, 0) -> ack(m-1,1)
    |(m,n) -> ack(m-1, ack(m, n-1))

ack(3,11)// result: 16381

//4.6

let time f =
    let start = System.DateTime.Now in
    let res = f () in
    let finish = System.DateTime.Now in
    (res, finish - start);

time (fun () -> ack (3,11))

let timeArg1 f a= 
    time (fun () -> f a)

timeArg1 ack (3, 11)


