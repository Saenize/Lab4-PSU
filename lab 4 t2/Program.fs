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

// Случайное число
let randInt() =
    let random = System.Random()
    random.Next(-9, 10)

// Функция создания случайного дерева
let randomTree minDepth maxDepth =
    let rng = System.Random()
    let rec build depth =
        if depth >= maxDepth then
            Empty
        else
            if (rng.Next(0, 2) = 0) && (depth > minDepth) then 
                Empty
            else
                let value = randInt()
                Node(value, build (depth + 1), build (depth + 1))
    build 0

let rec foldNode tree f acc =
    match tree with
    | Empty -> acc
    | Node(value, left, right) as node ->
        let newAcc = f node acc
        let accLeft = foldNode left f newAcc
        foldNode right f accLeft

let getPositiveLeaves tree : int list =
    foldNode tree
        (fun node acc ->
            match node with
            | Node(value, Empty, Empty) when value > 0 -> value :: acc
            | _ -> acc)
        []


[<EntryPoint>] 
let main args =  
    let tree = randomTree 2 4
    printfn "Исходное дерево:"
    printTree tree



    let positiveList = getPositiveLeaves tree
    printf "Список положительных листьев дерева: %A" positiveList
// Результат: 3
    //printfn "Список положительных листьев: %A" positiveNumbers;
    //for 
    0
