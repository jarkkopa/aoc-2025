let input = "inputs/day06.txt" |> System.IO.File.ReadAllLines

let split (withStr: string)(a: string) = a.Split withStr
let trim (a: string) = a.Trim()

let toOp x =
    match x with
    | "+" -> (+)
    | "*" -> (*)
    | _ -> failwith "Unknown operator"

let toCalc x =
    match x with
    | head :: tail -> (toOp head, tail |> List.map int64)
    | _ -> failwith "Invalid line"

input
|> Array.map (split " " >> Array.map trim >> Array.where (fun (x: string)-> x.Length > 0))
|> Array.transpose
|> Array.map (Array.rev >> Array.toList >> toCalc >> (fun (op, nums) -> List.reduce op nums))
|> Array.sum
|> printfn "Part one: %A"