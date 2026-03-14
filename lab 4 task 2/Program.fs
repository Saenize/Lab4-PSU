open System

type NTree =
    | Leaf of int
    | Branch of int * NTree list

let getPositiveLeaves (tree: NTree) =
    let rec fold acc currentTree =
        match currentTree with
        | Leaf value when value > 0 -> value :: acc
        | Leaf _ -> acc
        | Branch (_, children) ->
            List.fold fold acc children

    fold [] tree
    |> List.rev

[<EntryPoint>] 
let main args =  
    let testTree =
        Branch(5,
            [Leaf 10;
            Branch(3, [Leaf 0; Leaf 15]);
            Leaf -2;
            Branch(-1, [Leaf 20; Branch(7, [Leaf 25])])])
    printfn "Исходное дерево:"
    printfn "%A" testTree
    let result = getPositiveLeaves testTree
    printfn "Положительные листья: %A" result
    0