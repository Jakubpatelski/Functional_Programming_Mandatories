//Question 3.1
let triNum = 
    Seq.initInfinite (fun i -> i * (i + 1) / 2)
triNum |> Seq.take 5

let triNumC = 
    Seq.initInfinite(fun i -> i * (i+1)/2)
    |> Seq.cache
triNumC |> Seq.take 5

//Question 3.2
let rec myFilterOddIndex s =
    seq { //A lazy wrapper — means "don't run anything inside until someone asks for a value"
        yield Seq.item 0 s //takes index 0 of s → gives back 0, PAUSE
        yield! myFilterOddIndex (Seq.skip 2 s)  // LAZILY recurse, skipping 2, only runs when someone asks for more
    }
myFilterOddIndex triNum

//Question 3.3
// Seq.zip triNum triNum
let rec seqZip s1 s2 = 
    seq {
        let e1 = Seq.item 0 s1 // take first element of s1
        let e2 = Seq.item 0 s2 // take first element of s2
        yield(e1, e2) //Yield(produce) them as a tuple
        yield! seqZip (Seq.tail s1) (Seq.tail s2) //recursively call zipSeq with the "tails" of the sequences
        }
seqZip triNum triNum

//Question 4
exception FigError of string
type Point = P of double * double
type Fig =
    | Circle of Point * double
    | Line of Point * Point
    | Move of double * double * Fig
    | Combine of Fig list
    | Label of string * Fig
    | Ref of string
let figEx01 = Combine [Circle(P(1.0,1.0),2.0);Line(P(0.0,0.0),P(1.0,1.0))]

//Question 4.1
let rectEx =
    Combine [
        Line(P(-1.0, 1.0), P(1.0, 1.0))    // top
        Line(P(1.0, 1.0), P(1.0, -1.0))    // right
        Line(P(1.0, -1.0), P(-1.0, -1.0))  // bottom
        Line(P(-1.0, -1.0), P(-1.0, 1.0))  // left
    ]

let rect (x1, y1) (x2, y2) =
    Combine [
        Line(P(x1, y1), P(x2, y1))  // top
        Line(P(x2, y1), P(x2, y2))  // right
        Line(P(x2, y2), P(x1, y2))  // bottom
        Line(P(x1, y2), P(x1, y1))  // left
    ]
rect (-2.0,1.0) (1.0,-1.0)

//Question 4.2

let figEx02 =
    Combine [Label("c",Circle(P(0.0,0.0),1.0));
    Move(1.0,1.0,Ref "c");
    Move(2.0,2.0,Ref "c")]

let rec  buildEnv fig =
    match fig with 
    | Circle _ -> Map.empty
    | Line _ -> Map.empty
    | Ref _ -> Map.empty
    | Move(_, _, f) -> buildEnv f
    | Label(name, f) -> Map.add name f (buildEnv f)
    | Combine figs ->
        List.fold (fun acc f -> // List.fold starts with Map.empty because that is the initial accumulator value we give it — it is the starting point before processing any figures
            Map.fold (fun a k v -> Map.add k v a) acc (buildEnv f)
        ) Map.empty figs  // record label, recurse inside

let envEx02 = buildEnv figEx02

//Question 4.3
let rec substFigRefs env fig =
    match fig with
    | Circle _ -> fig // nothing to substitute
    | Line _ -> fig // nothing to substitute
    | Ref name-> substFigRefs env (Map.find name env)  // look up and substitute
    | Label(_, f) -> substFigRefs env f           // remove label, recurse inside
    | Move(dx, dy, f) -> Move(dx, dy, substFigRefs env f)      // keep move, recurse inside
    | Combine figs -> Combine(List.map (substFigRefs env) figs) // recurse on each figure

let substEx02 = substFigRefs envEx02 figEx02


let rec reduceMove (fig: Fig) : Fig =
    reduceMoveDelta 0.0 0.0 fig
and reduceMoveDelta (dx: float) (dy: float) (fig: Fig) : Fig =
    match fig with
    | Circle(P(x,y), r) -> Circle(P(x+dx, y+dy), r)          // apply accumulated offset
    | Line(P(x1,y1), P(x2,y2)) -> Line(P(x1+dx, y1+dy), P(x2+dx, y2+dy)) // apply to both points
    | Move(ddx, ddy, f) -> reduceMoveDelta (dx+ddx) (dy+ddy) f     // accumulate offset
    | Combine figs  -> Combine(List.map (reduceMoveDelta dx dy) figs)
    | Label _ -> failwith "unexpected Label"
    | Ref _ -> failwith "unexpected Ref"
let reduceEx02 = reduceMove substEx02