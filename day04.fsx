type Symbol = Roll | Empty

let input = "inputs/day04.txt" |> System.IO.File.ReadAllLines

let height = input.Length
let width = input |> Seq.head |> Seq.length

let toSymbol x =
    match x with
    | '@' -> Roll
    | _ -> Empty

let grid =
    input
    |> Seq.mapi (fun y row ->
        row |> Seq.mapi (fun x value ->
            ((x,y), toSymbol value)
        )
    )
    |> Seq.collect id

let gridMap =
    grid
    |> Map.ofSeq

let getSymbol x y =
    gridMap |> Map.find (x, y)

let neighbors x y =
    [ (x-1, y-1)
      (x-1, y)
      (x-1, y+1)
      (x, y-1)
      (x, y+1)
      (x+1, y-1)
      (x+1, y)
      (x+1, y+1)]
    |> Seq.where (fun (x, y) ->
        x >= 0 && x < (width) && y >= 0 && (y < height)
    )

let nearRolls x y =
    let near = neighbors x y
    near
    |> Seq.where (fun pos ->
        gridMap |> Map.find pos = Roll
    )

grid
|> Seq.where (fun (_, symbol) -> symbol = Roll)
|> Seq.map (fun ((x, y), _) -> ((x, y), nearRolls x y))
|> Seq.where (fun (_, near) -> (near |> Seq.length) < 4)
|> Seq.map fst
|> Seq.length
|> printfn "Part one: %A"