Minesweeper
===

## Introduction

My game is Minesweeper. You can see the details about Minesweeper here. [https://en.wikipedia.org/wiki/Minesweeper_(video_game)](https://en.wikipedia.org/wiki/Minesweeper_(video_game))

## How to play?

When you run the program using 'dotnet run', you can see the message that requires you to enter the width, height, and bomb ratio. After entering such parameter, the board with corresponding size will be displayed. If you enter the any coordinate inside the board, it will open the cell and keep going with the traditional Minesweeper rules. You can win if you open every cell except bombs

## How to flag?

As you know common Minesweeper games provide a flag feature. Your default mode is Open mode. You can switch the mode by entering coordinate x = 0, y = 0. Please note that it is impossible to switch the mode into Flag mode at the first turn.

## Requirement

- Chain open function : When you open the cell that has 0 bomb nearby, then it will open adjacent cells as large as possible
- Prevent impossible case : you can clear the game if you don't make any mistakes
- First touch doesn't explode the bomb : the first move never open the cell that has bomb
