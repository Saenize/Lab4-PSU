open System

type NTree =
    | Leaf of string
    | Branch of string * NTree list

// Функця аналог map для дерева
let rec mapTree (f: string -> string) tree =
    match tree with
    | Leaf value -> Leaf (f value)
    | Branch (value, children) ->
        Branch (f value, List.map (mapTree f) children)


let replaceFirstChar newChar (str: string) =
    if str.Length = 0 then
        str
    else
        string newChar + str.[1..]

// Функция замены первого символа во всех узлах дерева
let replaceInTree newChar tree =
    mapTree (replaceFirstChar newChar) tree

// Функция проверки ввода символа
let isValidChar (input: string) =
    if input.Length <> 1 then
        false
    else
        true

// Функция ввода 
let rec getValidInput () = 
    printf "Введите символ: "
    let input = Console.ReadLine()
    if isValidChar input then
        input
    else
        printfn "Неверный ввод. Введите заново"
        getValidInput()


[<EntryPoint>] 
let main args =  
    let inputChar = getValidInput()
    let nTree = Branch("root",
        [Leaf "child1"; Branch("child2", 
        [Leaf "grand1"; Leaf "grand2"]);
         Leaf "child3"])

    let resultTree = replaceInTree inputChar nTree

    printfn "Исходное дерево:"
    printfn "%A" nTree
    printfn "Дерево после замены первого символа:"
    printfn "%A" resultTree
    0
