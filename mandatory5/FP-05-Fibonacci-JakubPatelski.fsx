//5.1
type 'a BinTree =
    | Leaf
    | Node of 'a * 'a BinTree * 'a BinTree

let rec inOrder tree = 
    match tree with
    | Leaf -> []
    | Node(value, left, right) -> (inOrder left) @ [value] @ (inOrder right)

let intBinTree =
    Node(43,
    Node(25, Node(56,Leaf, Leaf), Leaf),
    Node(562, Leaf, Node(78, Leaf, Leaf)))

inOrder intBinTree

//5.2
let rec mapInOrder f tree =
    match tree with
    | Leaf -> Leaf
    | Node(value, left, right) ->
        let mappedLeft  = mapInOrder f left   // Left first
        let mappedVal   = f value             // Then root
        let mappedRight = mapInOrder f right  // Then right
        Node(mappedVal, mappedLeft, mappedRight)
mapInOrder (fun (x: int) -> x+1) intBinTree;

//Can you give an example of why mapInOrder might give a result different from mapPostOrder, but the
//result tree retruned in both cases is still the same.

//The resulting tree will be identical because both functions eventually visit every node and apply the function f to each value. 
//However, if the function f does more than just return a value (i.e., it has side effects), the "world" around the tree will look different depending on which order you chose.

//5.3
let rec foldInOrder f acc tree =
    match tree with 
    | Leaf -> acc
    | Node (value, left, right) ->
        foldInOrder f (f value (foldInOrder f acc left)) right

let floatBinTree = 
    Node(43.0,
    Node(25.0, Node(56.0,Leaf, Leaf), Leaf),
    Node(562.0, Leaf, Node(78.0, Leaf,Leaf)))

foldInOrder (fun n (a: float) -> a + n) 0.0 floatBinTree