module Game

open System
open Board
open Check

type GameMode =
    | Open
    | Flag

let Switch (mode: GameMode) =
    match mode with
    | Open -> Flag
    | Flag -> Open

//open the chosen cell
let rec Select (x: int) (y: int) (board: array<array<int * int * int>>) = 
    if x < 1 || x > board.Length || y < 1 || y > board[x - 1].Length then board
    else
        let isBomb, Count, isOpen = board[x - 1][y - 1]
        if isOpen = 1 then board
        else
            board[x - 1][y - 1] <- (isBomb, Count, 1)
            if isBomb = 0 && Count = 0 then
                for i in [-1; 0; 1] do
                    for j in [-1; 0; 1] do
                        if i <> 0 || j <> 0 then Select (x + i) (y + j) board |> ignore
                board
            else board

let trd tuple = (fun (_, _, t) -> t) tuple

//When you re-open the opened cell that flag all the adjacent bombs, open the neighbor cells
let OpenNeighbors (x: int) (y: int) (board: array<array<int * int * int>>) =
    let boundary (x, y) = x >= 0 && x < board.Length && y >= 0 && y < board[x].Length
    let neighbors x y = 
        [ for dx in -1 .. 1 do
            for dy in -1 .. 1 do
                if dx <> 0 || dy <> 0 then yield (x + dx, y + dy) ]
        |> List.filter boundary
    let Flagged =
        neighbors (x - 1) (y - 1)
        |> List.fold (fun acc (i, j) -> if (trd (board[i][j])) = 2 then acc + 1 else acc) 0
    printfn $"Flagged = {Flagged}"
    let _, Count, _ = board[x - 1][y - 1]
    printfn $"Count = {Count}"
    if Flagged = Count then
        neighbors (x - 1) (y - 1)
        |> List.fold (fun acc (i, j) -> if (trd (board[i][j])) <> 2 then Select (i + 1) (j + 1) acc else acc) board
    else board

let FlagBomb (x: int) (y: int) (board: array<array<int * int * int>>) =
    let isBomb, Count, isOpen = board[x - 1][y - 1]
    if isOpen = 0 then
        board[x - 1][y - 1] <- (isBomb, Count, 2)
    else if isOpen = 2 then
        board[x - 1][y - 1] <- (isBomb, Count, 0)
    board

//it guarantees that the first touch doesn't open the bomb
let rec OpenFirst (width: int) (height: int) (ratio: float) =
    let initBoard = [for i in 1 .. height do [for j in 1 .. width do (0,0,0)]] |> List.map (List.toArray) |> List.toArray
    initBoard |> MakeBoard |> PrintBoard
    printfn "Select the coordinate to open"
    printf "x = "
    let x = try Console.ReadLine () |> Convert.ToInt32 with _ -> -1
    printf "y = "
    let y = try Console.ReadLine () |> Convert.ToInt32 with _ -> -1
    if x < 1 || x > initBoard.Length || y < 1 || y > initBoard[x - 1].Length then printfn "invalid input"; OpenFirst width height ratio
    else
        printfn "A random board is being generated..."
        printfn "(The ratio of bombs and the size of the board can affect board generation time)"
        let board = RandomArrayGenerate width height ratio x y
        Select x y board |> MakeBoard |> PrintBoard
        board

//execute the game recursively
let rec GameLoop KeepGoing (board: array<array<int * int * int>>) (mode: GameMode) =
    if KeepGoing then
        printfn $"{mode} mode is activated (enter x = 0, y = 0 to switch the mode)"
        if mode = Open then printfn "Select the coordinate to open" else printfn "Select the coordinate to flag"
        printf "x = "
        let x = try Console.ReadLine () |> Convert.ToInt32 with _ -> -1
        printf "y = "
        let y = try Console.ReadLine () |> Convert.ToInt32 with _ -> -1
        if x < 1 || x > board.Length || y < 1 || y > board[x - 1].Length then
            if x = 0 && y = 0 then board |> MakeBoard |> PrintBoard; GameLoop true board (Switch mode) else board |> MakeBoard |> PrintBoard; GameLoop true board mode
        else
            if mode = Open then
                let isBomb, _, isOpen = board[x - 1][y - 1]
                if isOpen = 2 then
                    board |> MakeBoard |> PrintBoard; printfn "you can't open the flagged cell"; GameLoop true board mode
                else if isBomb = 1 then
                    board |> GameOver |> PrintBoard; GameLoop false board mode
                else if isOpen = 1 then
                    OpenNeighbors x y board |> MakeBoard |> PrintBoard; if CheckWin board then printf "You win!"; GameLoop false board mode else GameLoop true board mode
                else
                    Select x y board |> MakeBoard |> PrintBoard
                    if CheckWin board then printf "You win!"; GameLoop false board mode else GameLoop true board mode
            else
                let isBomb, _, isOpen = board[x - 1][y - 1]
                if isOpen = 0 || isOpen = 2 then
                    FlagBomb x y board |> MakeBoard |> PrintBoard |> ignore
                else
                    board |> MakeBoard |> PrintBoard; printfn "You can't flag the opened cell"
                GameLoop true board mode
    else printf "Game end"

let rec Game () =
    printfn "Enter the size of the board (width * height)"
    printf "width (5<=width<=50) = "
    let width = try Console.ReadLine () |> Convert.ToInt32 with _ -> -1
    if width < 5 || width > 50 then printfn "invalid input"; Game ()
    else 
        printf "height (5<=height<=50) = "
        let height = try Console.ReadLine () |> Convert.ToInt32 with _ -> -1
        if height < 5 || height > 50 then printfn "invalid input"; Game ()
        else
            printfn "Enter the ratio of Bomb from 0 to 1 (recommended to set below 0.2)"
            printf "ratio (0<=ratio<=1) = "
            let ratio = try Console.ReadLine () |> Convert.ToDouble with _ -> -1
            if ratio < 0 || ratio > 1 then printfn "invalid input"; Game ()
            else
                let board = OpenFirst width height ratio
                GameLoop true board Open
                0