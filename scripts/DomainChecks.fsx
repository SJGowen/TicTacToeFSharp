#load "../src/TicTacToe.Core/Domain.fs"
#load "../src/TicTacToe.Core/Strategies.fs"

open TicTacToe.Core

let position row column = { Row = row; Column = column }
let expect condition message =
    if not condition then failwith message
let hasError expected = function
    | Error actual -> actual = expected
    | Ok _ -> false
let winningLines =
    [ [ position 0 0; position 0 1; position 0 2 ]
      [ position 1 0; position 1 1; position 1 2 ]
      [ position 2 0; position 2 1; position 2 2 ]
      [ position 0 0; position 1 0; position 2 0 ]
      [ position 0 1; position 1 1; position 2 1 ]
      [ position 0 2; position 1 2; position 2 2 ]
      [ position 0 0; position 1 1; position 2 2 ]
      [ position 0 2; position 1 1; position 2 0 ] ]

let initial = Game.newGame Human Human
expect (Board.availableMoves initial.Board |> List.length = 9) "A new board should have nine legal moves."
expect (Board.outcome initial.Board = InProgress) "A new game should still be in progress."
expect
    (Board.cellAt (position -1 0) initial.Board |> hasError (OutOfBounds(position -1 0)))
    "Reading a position outside the board should return an error."

for line in winningLines do
    let board =
        line
        |> List.fold
            (fun result position ->
                result |> Result.bind (Board.tryPlace position X))
            (Ok Board.empty)
        |> Result.defaultWith (fun error -> failwithf "Unexpected board error: %A" error)

    expect (Board.winningLine board = Some(X, line)) "Every row, column, and diagonal should be recognized as a win."

let afterFirstMove =
    Game.play (position 1 1) initial
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect (Board.cellAt (position 1 1) afterFirstMove.Board = Ok(Occupied X)) "X should occupy the chosen position."
expect (afterFirstMove.CurrentPlayer = O) "The turn should pass to O after a legal move."
expect (Board.cellAt (position 1 1) initial.Board = Ok Empty) "Playing a move should leave the previous board unchanged."

expect
    (EasyStrategy.chooseMove (fun _ -> 0) initial = Ok(position 0 0))
    "Easy should choose the first legal move selected by its chooser."

expect
    (EasyStrategy.chooseMove (fun count -> count - 1) afterFirstMove = Ok(position 2 2))
    "Easy should choose among legal moves and never select an occupied position."

expect
    (EasyStrategy.chooseMove (fun _ -> -1) initial
     |> hasError (InvalidChoiceIndex(-1, 9)))
    "An invalid choice from the injected chooser should be reported."

expect
    (Game.play (position 1 1) afterFirstMove |> hasError (OccupiedPosition(position 1 1)))
    "A move cannot occupy an already-used position."

expect
    (Game.play (position -1 0) initial |> hasError (OutOfBounds(position -1 0)))
    "A move outside the board should return an error."

let playMoves moves =
    moves
    |> List.fold
        (fun state move ->
            state
            |> Result.bind (fun game -> Game.play move game))
        (Ok(Game.newGame Human Human))

let wonGame =
    playMoves
        [ position 0 0
          position 1 0
          position 0 1
          position 1 1
          position 0 2 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (match Board.outcome wonGame.Board with
     | Won(X, line) -> line.Length = 3
     | _ -> false)
    "Three X pieces in a row should produce a winning outcome."

expect
    (Game.play (position 2 2) wonGame |> hasError GameAlreadyComplete)
    "A completed game should reject further moves."

expect
    (EasyStrategy.chooseMove (fun _ -> 0) wonGame |> hasError GameFinished)
    "Easy should not suggest a move after the game is won."

let drawGame =
    playMoves
        [ position 0 0
          position 0 1
          position 0 2
          position 1 1
          position 1 0
          position 1 2
          position 2 1
          position 2 0
          position 2 2 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect (Board.outcome drawGame.Board = Draw) "A full board without a winning line should be a draw."
expect
    (EasyStrategy.chooseMove (fun _ -> 0) drawGame |> hasError GameFinished)
    "Easy should not suggest a move after a draw."

let mediumWinningGame =
    playMoves
        [ position 0 0
          position 1 0
          position 0 1
          position 1 1 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (MediumStrategy.chooseMove (fun _ -> 0) mediumWinningGame = Ok(position 0 2))
    "Medium should take an immediate win before any fallback choice."

let mediumBlockingGame =
    playMoves
        [ position 1 0
          position 0 0
          position 2 0
          position 0 1 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (MediumStrategy.chooseMove (fun _ -> 0) mediumBlockingGame = Ok(position 0 2))
    "Medium should block O's immediate win."

expect
    (MediumStrategy.chooseMove (fun count -> count - 1) initial = Ok(position 2 2))
    "Medium should use the injected fallback chooser when there is no tactical move."

let hardWinGame =
    playMoves
        [ position 0 0
          position 1 0
          position 0 1
          position 1 1 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (HardStrategy.chooseMove (fun _ -> 0) hardWinGame = Ok(position 0 2))
    "Hard should take an immediate win."

let hardBlockingGame =
    playMoves
        [ position 1 0
          position 0 0
          position 2 0
          position 0 1 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (HardStrategy.chooseMove (fun _ -> 0) hardBlockingGame = Ok(position 0 2))
    "Hard should block an opponent's immediate win."

expect
    (HardStrategy.chooseMove (fun _ -> 0) initial = Ok(position 1 1))
    "Hard should take the center when no win or block is available."

let hardForkGame =
    playMoves
        [ position 0 0
          position 1 1
          position 2 2 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (HardStrategy.chooseMove (fun _ -> 0) hardForkGame = Ok(position 0 1))
    "Hard should use an edge to block opposite-corner threats."

let hardCornerGame =
    playMoves
        [ position 0 1
          position 1 1
          position 2 0
          position 2 2 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (HardStrategy.chooseMove (fun _ -> 0) hardCornerGame = Ok(position 0 0))
    "Hard should prefer an available corner after win, block, center, and fork priorities."

let extremeWinningGame =
    playMoves
        [ position 0 0
          position 1 0
          position 0 1
          position 1 1 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (ExtremeStrategy.chooseMove (fun _ -> 0) extremeWinningGame = Ok(position 0 2))
    "Extreme should take an immediate win."

let extremeBlockingGame =
    playMoves
        [ position 1 0
          position 0 0
          position 2 0
          position 0 1 ]
    |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

expect
    (ExtremeStrategy.chooseMove (fun _ -> 0) extremeBlockingGame = Ok(position 0 2))
    "Extreme should block an opponent's immediate win."

expect
    (ExtremeStrategy.scoreMove initial.Board X (position 1 1)
     |> Result.isOk)
    "Extreme should score the center move on an empty board."

expect
    (ExtremeStrategy.chooseMove (fun _ -> 0) initial
     |> function
        | Ok position -> Board.availableMoves initial.Board |> List.contains position
        | Error _ -> false)
    "Extreme should only choose a legal move on an empty board."

printfn "Domain checks passed."
