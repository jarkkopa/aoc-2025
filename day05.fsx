let input = "inputs/day05.txt" |> System.IO.File.ReadAllText

let split (withStr: string)(a: string) = a.Split withStr

let (ranges, items) =
    input
    |> split "\n\n"
    |> (fun x ->
            (x[0] |> split "\n" |> Array.map ((split "-") >> Array.map int64 >> (fun b -> (b[0], b[1]))),
            x[1] |> split "\n" |> Array.map int64)
        )

let withinRange (rangeStart, rangeEnd) item =
    item >= rangeStart && item <= rangeEnd

let inRanges ranges item =
    ranges |> Array.where(fun r -> withinRange r item)
    
items
|> Array.map (inRanges ranges)
|> Array.where (fun x -> (Array.length x) > 0)
|> Array.length
|> printfn "Part one: %A"