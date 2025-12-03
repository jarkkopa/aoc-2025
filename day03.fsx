let input = "inputs/day03.txt" |> System.IO.File.ReadAllLines

let charToInt x = x |> System.Char.ToString |> int

let index x =
    x
    |> Array.mapi (fun i v -> (charToInt v, i))

let compareBatteries (v1: int, i1: int) (v2:int, i2: int) =
    let a = compare v2 v1
    if a = 0 then compare i1 i2
    else a
    
let findFirst x =
    x
    |> Array.take (Array.length x - 1)
    |> index
    |> Array.sortWith compareBatteries

let firstNum x =
    x
    |>findFirst
    |> Array.head

let lastNum firstPos x =
    x
    |> Array.where (fun (v, i) -> i > firstPos)

let solve t =
    let f = firstNum t
    let s =
        t
        |> index
        |> lastNum (snd f)
        |> Array.sortWith compareBatteries
        |> Array.head
    $"{fst f}{fst s}" |> int

input
|> Array.map Seq.toArray
|> Array.map solve
|> Array.sum
|> printfn "Part one: %A"