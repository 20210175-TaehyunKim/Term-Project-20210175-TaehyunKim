module Check

open System

//return true if user open every cell except bombs
let CheckWin (board: array<array<int * int * int>>) = 
    board |> Array.forall (Array.forall (fun (x, _, z) -> x = 1 || z = 1))

//check whether it is possible to solve the board
let isValid (initX: int) (initY: int) (board: array<array<int * int * int>>) = 
    let height = board.Length
    let width = board[0].Length
    let state = board |> Array.map (Array.map (fun _ -> 0)) // 0: closed 1: open 2: flaged
    let mutable cond = true
    let fst t = (fun (x, _, _) -> x) t
    let snd t = (fun (_, x, _) -> x) t
    let boundary (x, y) = x >= 0 && x < height && y >= 0 && y < width
    let neighbors x y = 
        [ for dx in -1 .. 1 do
            for dy in -1 .. 1 do
                if dx <> 0 || dy <> 0 then yield (x + dx, y + dy) ]
        |> List.filter boundary
    let rec openCell x y =
        state[x][y] <- 1
        if (fst (board[x][y])) = 0 && (snd (board[x][y])) = 0 then
            for (i, j) in neighbors x y do if state[i][j] = 0 then openCell i j
    openCell (initX - 1) (initY - 1)
    while cond do
        cond <- false
        for i in 0 .. height - 1 do
            for j in 0 .. width - 1 do
                if state[i][j] = 1 then
                    if (snd (board[i][j])) > 0 then
                        let flaggedBomb =
                            neighbors i j
                            |> List.map (fun (x, y) -> if state[x][y] = 2 then fst (board[x][y]) else 0)
                            |> List.fold (fun acc x -> acc + x) 0
                        let closedCell =
                            neighbors i j
                            |> List.map (fun (x, y) -> if state[x][y] = 0 then 1 else 0)
                            |> List.fold (fun acc x -> acc + x) 0
                        if closedCell > 0 && flaggedBomb = snd (board[i][j]) then
                            neighbors i j
                            |> List.map (fun (x, y) -> if state[x][y] = 0 then openCell x y)
                            |> ignore
                            cond <- true
                        if closedCell > 0 && (flaggedBomb + closedCell = snd (board[i][j])) then
                            neighbors i j
                            |> List.map (fun (x, y) -> if state[x][y] = 0 then state[x][y] <- 2)
                            |> ignore
                            cond <- true
    let lst = [for i in 0 .. height - 1 do for j in 0 .. width - 1 do yield (i, j)]
    lst |> List.map (fun (i, j) -> if state[i][j] = 1 || (fst (board[i][j])) = 1 then true else false) |> List.fold (fun acc x -> acc && x) true    