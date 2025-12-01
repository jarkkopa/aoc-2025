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

let numOfWraps cur newPos = 
    let sum = cur + newPos
    if cur = 0 then abs(sum / 100)
    elif sum >= 100 then sum / 100
    elif sum < 0 then (-sum + 100) / 100
    elif sum = 0 then 1
    else 0

let result =
    (startPos, input)
    ||> Array.mapFold(fun acc step ->
        let rotation = toRotation step
        let newPos = rotation + acc
        let endPos = wrapAround newPos // for part 1
        let numOfClicks = numOfWraps acc rotation // for part 2
        ((endPos, numOfClicks), endPos)
    )
    |> fst

result |> Array.where (fun (x, _) -> x = 0) |> Array.length |> printfn "Part one: %A"
result |> Array.sumBy snd |> printfn "Part two: %A" 