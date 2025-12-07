let input = "inputs/day07.txt" |> System.IO.File.ReadAllLines

let split (withStr: string)(a: string) = a.Split withStr

let grid =
    input
    |> Array.map Seq.toArray
let rows = grid.Length
let cols = grid[0].Length

let rec runBeam (pos: int*int) (numOfSplit: int) (diagram: char array array) =
    match pos with
    | (x, y) when x = cols -> runBeam (0, y + 1) numOfSplit diagram
    | (_, y) when y = rows -> numOfSplit
    | (x, y) ->
        let cur = diagram.[y].[x]
        let top = diagram.[y-1].[x]
        match (cur, top) with
        | ('^', '.') ->
            // Splitter without beam
            runBeam (x+1, y) numOfSplit diagram
        | ('^', '|') ->
            // Splitter with beam on top
            let left = diagram.[y].[x-1]
            let right = diagram.[y].[x+1]
            match (left, right) with
            | ('.', '|') ->
                diagram.[y].[x-1] <- '|'
                runBeam (x+1, y) (numOfSplit+1) diagram
            | ('|', '.') ->
                diagram.[y].[x+1] <- '|'
                runBeam (x+1, y) (numOfSplit+1) diagram
            | ('.', '.') ->
                diagram.[y].[x-1] <- '|'
                diagram.[y].[x+1] <- '|'
                runBeam (x+1, y) (numOfSplit+1) diagram
            | _ ->
                // Already has beam on both sides
                runBeam (x+1, y) numOfSplit diagram
        | (_, 'S') ->
            diagram.[y].[x] <- '|'
            runBeam (x+1, y) numOfSplit diagram
        | ('.', '|') ->
            diagram.[y].[x] <- '|'
            runBeam (x+1, y) numOfSplit diagram
        | _ -> runBeam (x+1, y) numOfSplit diagram

grid
|> runBeam (0, 1) 0
|> printfn "Part one: %A"
