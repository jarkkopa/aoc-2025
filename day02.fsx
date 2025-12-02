let input = "inputs/day02.txt" |> System.IO.File.ReadAllText

let split (withStr: string)(a: string) = a.Split withStr

let isInvalid (x: int64) =
    let a = x.ToString()
    let half = a.Substring(a.Length / 2)
    a = half + half

let rec hasRepeatedDigits chunkSize value =
    let isInv =
        value
        |> Seq.toArray
        |> Array.chunkBySize chunkSize
        |> Array.distinct
        |> Array.length = 1
    if isInv || chunkSize = 1 then isInv
    else hasRepeatedDigits (chunkSize - 1) value

let isInvalidPart2 (x: int64) =
    let a = x.ToString()
    let maxPartLength = a.Length / 2
    if maxPartLength = 0 then false
    else hasRepeatedDigits maxPartLength a

let rec findInvalidIds (invalidFunc: int64 -> bool) first last invalids =
    let cur = invalidFunc last
    let newInvalids =
        match cur with
        | true -> [|yield! invalids; last|]
        |_ -> invalids
    if first = last then newInvalids
    else findInvalidIds invalidFunc first (last - 1L) newInvalids

let solve idMethod x =
    x
    |> split ","
    |> Array.map((split "-") >> (Array.map int64))
    |> Array.map (fun x -> findInvalidIds idMethod x.[0] x.[1] Array.empty)
    |> Array.collect id
    |> Array.sum

input |> solve isInvalid |> printfn "Part one: %A" 
input |> solve isInvalidPart2 |> printfn "Part two: %A" 