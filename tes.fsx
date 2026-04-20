let cartesian2 xsq ysq =
    seq { for x in xsq do
                    for y in ysq do
                    yield (x,y) }//yield is the keyword that adds an item to the resulting collection.
cartesian2 [1 .. 3] ['a' .. 'd']//val it: (int * char) seq = seq [(1, 'a'); (1, 'b'); (1, 'c'); (1, 'd'); ...]
//Think of seq { ... } as a factory. The for loops are the machinery, and yield is the worker placing a finished product onto the conveyor belt.

//Non-blocking: yield doesn't "return" from the function and stop it. It produces a value and then allows the loop to continue to find the next value.

//Lazy Evaluation: The value isn't actually created until someone asks for it (e.g., by printing it or converting it to a list). This makes it memory efficient for massive datasets.

//When yield! is Actually Useful
//The most common use for yield! is when you are combining sequences or writing recursive functions.

let colors = ["red"; "blue"]
let shapes = ["circle"; "square"]

let masterList = seq {
    yield! colors
    yield! shapes
    // yield "triangle" // Adding a single item at the end
}
masterList //it combined two lists
// Result: seq ["red"; "blue"; "circle"; "square"; "triangle"]

//In functional programming, "monadic" describes a design pattern that lets you chain operations together while the language automatically handles "behind-the-scenes" logic—like error handling, state, or asynchronous waiting.
//How to define mySeq?
//Define a MySeqBuilder class with For and Yield:
type MySeqBuilder() =
    member this.For(xs, f) = Seq.collect f xs
    member this.Yield y = Seq.singleton y
//Make an object of that class:
let mySeq = new MySeqBuilder()
//The object can now build a computation expression:
mySeq { for i in [1 .. 3] do
            for ch in ['a' .. 'd'] do
            yield (i, ch) }
Seq.collect (fun x -> Seq.singleton (x*x)) [1..3]
let cartesian3 sqx sqy =
    mySeq{ for x in sqx do
            for y in sqy do
            yield (x,y) }
let inner x sqy = mySeq{ for y in sqy do yield (x,y) } //x = [1;2;3] y = element form sqy so (x,y) = ([x],y)   
inner [1 .. 3] ['a' .. 'd'] //[([1; 2; 3], 'a'); ([1; 2; 3], 'b'); ([1; 2; 3], 'c'); ([1; 2; 3], 'd')]


seq {
    yield 1        // gives: 1
    yield! [2; 3]  // gives: 2, 3  (whole sequence), // unpacks the list and gives 2, then 3
}
//yield gives back ONE value and PAUSES
//The key thing is pause — it gives one value and waits until someone asks for the next one.

let d = [1;20;3]
Seq.item 1 d