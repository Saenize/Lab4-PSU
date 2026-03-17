open System

type BinaryTreeString =
    | Empty
    | Node of value: string * left: BinaryTreeString * right: BinaryTreeString

// Функция вывода дерева
let printTree tree =
    let rec printNode depth tree =
        match tree with
        | Empty -> ()
        | Node(value, left, right) ->
            printfn "%s%s" (String.replicate (depth * 4) " ") value
            printNode (depth + 1) left
            printNode (depth + 1) right

    printNode 0 tree


// Функция замены первого символа в каждом узле дерева
let replaceFirstChar newChar tree =
    let replaceInString str =
        if String.length str = 0 then
            str
        else
            string newChar + str.[1..]

    let rec mapTree tree =
        match tree with
        | Empty -> Empty
        | Node(value, left, right) ->
            Node(replaceInString value, mapTree left, mapTree right)

    mapTree tree

// Функция создания случайной строки
let randString() =
    let rng = Random()
    let length = 7
    
    // Набор символов для строк
    let chars = "abcdefghijklmnopqrstuvwxyz"
    let charArray = chars.ToCharArray()
    
    // Генерируем строку
    Array.init length (fun _ -> charArray.[rng.Next(charArray.Length)])
    |> String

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
    let tree =
        Node(randString(),
        Node(randString(),
            Node(randString(), Empty, Empty),
            Empty),
        Node(randString(),
            Node(randString(), Empty, Empty),
            Node(randString(), Empty, Empty)))

    printfn "Исходное дерево:"
    printTree tree
    let newTree = replaceFirstChar inputChar tree
    printfn "Дерево после замены:"
    printTree newTree
    0
