let d = [1;20;3]
Seq.item 3 d//so we take index 1 of d

let ret a b= 
    match Seq.tryItem a b with  
    | Some value -> value
    | None -> failwith "Dupa"
ret 0 d


let s123a = seq { yield 1
                  yield 2
                  yield 3 }
let listVersion = Seq.toList s123a
let doubled = Seq.map (fun x -> x * 2) s123a
doubled
Seq.sum s123a
let s123b = seq { yield 1
                  yield! seq [2; 3] };; //The ! (pronounced "bang") tells F#, "This isn't just one value; it's a whole collection. Open it up and yield every item inside it."
Seq.toList s123b

let rec from i = seq { yield i
                       yield! from (i+1)};;
from 10  
// |> Seq.take 5 
// |> Seq.toList

Seq.item 5 (from 10)
let sq1 = Seq.append [1; 2; 3] [4; 5; 6];;
sq1