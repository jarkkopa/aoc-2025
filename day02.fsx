let input = "inputs/day02.txt" |> System.IO.File.ReadAllText

let split (withStr: string)(a: string) = a.Split withStr

let isInvalid (x: int64) =
    let a = x.ToString()
    let half = a.Substring(a.Length / 2)
    a = half + half

let rec findInvalids first last invalids =
    let cur = isInvalid last
    let newInvalids =
        match cur with
        | true -> [|yield! invalids; last|]
        |_ -> invalids
    if first = last then newInvalids
    else findInvalids first (last - 1L) newInvalids
    
input
|> split ","
|> Array.map((split "-") >> (Array.map int64))
|> Array.map (fun x -> findInvalids x.[0] x.[1] Array.empty)
|> Array.collect id
|> Array.sum
|> printfn "Part one: %A" 
