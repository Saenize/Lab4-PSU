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
                let value = randString()
                Node(value, build (depth + 1), build (depth + 1))
    build 0


let replaceInString newChar str =
        if String.length str = 0 then
            str
        else
            string newChar + str.[1..]

let rec mapTree f tree =
    match tree with
    | Empty -> Empty
    | Node(value, left, right) ->
        Node(f value, mapTree f left, mapTree f right)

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
    let tree = randomTree 1 3
    printfn "Исходное дерево:"
    printTree tree
    let newTree = mapTree (replaceInString inputChar) tree
    printfn "Дерево после замены:"
    printTree newTree
    0
