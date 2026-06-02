module Board

open System
open Check

//change board into the string array array to visualize the board
let MakeBoard (lst: array<array<int * int * int>>) =
    lst |> Array.map (Array.map (fun (x, y, z) -> if z = 0 then " " else if z = 2 then "F" else (if x = 1 then "●" else $"{y}")))

//when the bomb is opened, set every bomb visible
let GameOver (lst: array<array<int * int * int>>) =
    lst |> Array.map (Array.map (fun (x, y, z) -> if x = 1 then"●" else (if z = 0 then " " else $"{y}")))

//print the board
let PrintBoard (lst: array<array<string>>)=
    printf "   "
    for i in 1 .. lst[0].Length do if i >= 10 then printf $"{i/10} " else printf $"  "
    printfn ""
    printf "  y"
    for i in 1 .. lst[0].Length do printf $"{i%10} "
    printfn ""
    let rec iter (lst: list<array<string>>) (layer: int) =
        match lst with
        | [] -> ()
        | hd :: tl ->
            if layer = 0 then printf " x┌"; (for i in 1 .. hd.Length - 1 do printf "─┬"); printfn "─┐"
            else printf $"  ├"; (for i in 1 .. hd.Length - 1 do printf "─┼"); printfn "─┤"
            if layer < 9 then printf $" {layer+1}│" else printf $"{layer+1}│"
            hd |> Array.fold (fun _ x -> (if (x = "F") || (x = "●") then printf $"\u001B[31m{x}\u001B[0m" else if x = "0" then printf $"{x}" else printf $"\u001B[32m{x}\u001B[0m"); printf "│") ()
            printfn ""
            if tl = [] then printf "  └"; (for i in 1 .. hd.Length - 1 do printf "─┴"); printfn "─┘" else iter tl (layer + 1)
    iter (Array.toList lst) 0

//get the first element of 3-elements tuple
let fst t = (fun (x, _, _) -> x) t

//decide the number of adjacent bomb
let Sum (i: int) (j: int) (lst: array<array<int * int * int>>) =
    let xlst = if i = 0 then [0; 1] else if i = lst.Length - 1 then [i - 1; i] else [i - 1; i; i + 1]
    let ylst = if j = 0 then [0; 1] else if j = lst[i].Length - 1 then [j - 1; j] else [j - 1; j; j + 1]
    let mutable t = 0;
    List.map (fun x -> List.map (fun y -> t <- t + fst (lst[x][y])) ylst) xlst |> ignore
    t

//modify generated board into valid form
let SetArray (lst: list<list<int * int * int>>) =
    let lst = lst |> List.map List.toArray |> List.toArray
    for i in 0 .. lst.Length - 1 do
        for j in 0 .. lst[i].Length - 1 do
            if lst[i][j] = (1, 0, 0) then () else lst[i][j] <- (0, Sum i j lst, 0)
    lst


//randomly generate the board that pass validation
let rec RandomArrayGenerate (width: int) (height: int) (ratio: float) (x: int) (y: int) =
    let BombNum = int (ratio * float (width * height))
    let BombList = ([0 .. (width * height) - 1]
        |> List.sortBy (fun _ -> Random().Next())
        |> List.truncate BombNum)
    if List.contains (x - 1 + width * (y - 1)) BombList then RandomArrayGenerate width height ratio x y
    else
        let lst = ([for i in 0 .. height - 1 do yield [for j in 0 .. width - 1 do yield j + width * i]]
            |> List.map (List.map (fun n -> if List.contains n BombList then (1, 0, 0) else (0, 0, 0))))
        let lst = lst |> SetArray
        if isValid x y lst then lst else RandomArrayGenerate width height ratio x y
        
    