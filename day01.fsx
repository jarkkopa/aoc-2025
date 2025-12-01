open System.Text.RegularExpressions

let input = "inputs/day01.txt" |> System.IO.File.ReadAllLines

let startPos = 50
let rotRegex = Regex(@"^([LR])(\d+)")

let toRotation x =
    let instruction = x |> rotRegex.Matches |> (fun m -> m[0].Groups[1].Value, m[0].Groups[2].Value)
    match instruction with
    | ("L", rot) -> - int rot
    | ("R", rot) -> int rot
    | _ -> failwith "invalid instruction"

let wrapAround x = (x % 100 + 100) % 100 

(startPos, input)
    ||> Array.mapFold(fun acc step ->
        let rotation = toRotation step
        let newPos = rotation + acc
        let wrapped = wrapAround newPos
        (wrapped, wrapped)
    )
    |> fst
    |> Array.where (fun x -> x = 0)
    |> Array.length
    |> printfn "Part one: %A"