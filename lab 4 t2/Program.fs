open System

type BinaryTree =
    | Empty
    | Node of value: int * left: BinaryTree * right: BinaryTree

// Функция вывода дерева
let printTree tree =
    let rec printNode depth tree =
        match tree with
        | Empty -> ()
        | Node(value, left, right) ->
            printfn "%s%i" (String.replicate depth "  ") value
            printNode (depth + 1) left
            printNode (depth + 1) right

    printNode 0 tree

// Функция поиска положительных листьев 
let getPositiveLeaves (tree: BinaryTree) =
    let rec fold acc currentTree =
        match currentTree with
        | Empty -> acc
        | Node(value, Empty, Empty) when value > 0 -> value :: acc 
        | Node(_, Empty, Empty) -> acc 
        | Node(_, left, right) -> 
            let accAfter = fold acc left
            fold accAfter right

    fold [] tree
    |> List.rev

// Случайное число
let randInt() =
    let random = System.Random()
    random.Next(-9, 10)

[<EntryPoint>] 
let main args =  
    let tree =
        Node(randInt(),
        Node(randInt(),
            Node(randInt(), Empty, Empty),
            Empty),
        Node(randInt(),
            Node(randInt(), Empty, Empty),
            Node(randInt(), Empty, Empty)))
    printfn "Исходное дерево:"
    printTree tree
    let positiveArray = getPositiveLeaves tree
    printfn "Список положительных листьев: %A" positiveArray
    0
