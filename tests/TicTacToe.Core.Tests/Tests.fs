module Tests

open Xunit
open TicTacToe.Core

let position row column = { Row = row; Column = column }

let playMoves moves =
    moves
    |> List.fold
        (fun state move ->
            state
            |> Result.bind (fun game -> Game.play move game))
        (Ok(Game.newGame Human Human))

[<Fact>]
let ``A new board has nine legal moves`` () =
    let game = Game.newGame Human Human

    Assert.Equal(9, Board.availableMoves game.Board |> List.length)
    Assert.Equal(InProgress, Board.outcome game.Board)

[<Fact>]
let ``A move is immutable and advances the turn`` () =
    let game = Game.newGame Human Human

    let afterMove =
        Game.play (position 1 1) game
        |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

    Assert.Equal(Ok Empty, Board.cellAt (position 1 1) game.Board)
    Assert.Equal(Ok(Occupied X), Board.cellAt (position 1 1) afterMove.Board)
    Assert.Equal(O, afterMove.CurrentPlayer)

[<Fact>]
let ``Occupied and out of bounds moves return errors`` () =
    let afterMove =
        Game.newGame Human Human
        |> Game.play (position 1 1)
        |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

    Assert.Equal(Error(OccupiedPosition(position 1 1)), Game.play (position 1 1) afterMove)
    Assert.Equal(Error(OutOfBounds(position -1 0)), Game.play (position -1 0) (Game.newGame Human Human))

[<Fact>]
let ``Every row column and diagonal is detected`` () =
    let lines =
        [ [ position 0 0; position 0 1; position 0 2 ]
          [ position 1 0; position 1 1; position 1 2 ]
          [ position 2 0; position 2 1; position 2 2 ]
          [ position 0 0; position 1 0; position 2 0 ]
          [ position 0 1; position 1 1; position 2 1 ]
          [ position 0 2; position 1 2; position 2 2 ]
          [ position 0 0; position 1 1; position 2 2 ]
          [ position 0 2; position 1 1; position 2 0 ] ]

    for line in lines do
        let board =
            line
            |> List.fold
                (fun state move ->
                    state |> Result.bind (Board.tryPlace move X))
                (Ok Board.empty)
            |> Result.defaultWith (fun error -> failwithf "Unexpected board error: %A" error)

        Assert.Equal(Some(X, line), Board.winningLine board)

[<Fact>]
let ``A full board is a draw`` () =
    let game =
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

    Assert.Equal(Draw, Board.outcome game.Board)

[<Fact>]
let ``Easy chooses a legal move through its injected chooser`` () =
    let game = Game.newGame Human Human

    Assert.Equal(Ok(position 0 0), EasyStrategy.chooseMove (fun _ -> 0) game)
    Assert.Equal(Ok(position 2 2), EasyStrategy.chooseMove (fun count -> count - 1) game)

[<Fact>]
let ``Medium takes a win before a fallback choice`` () =
    let game =
        playMoves
            [ position 0 0
              position 1 0
              position 0 1
              position 1 1 ]
        |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

    Assert.Equal(Ok(position 0 2), MediumStrategy.chooseMove (fun _ -> 0) game)

[<Fact>]
let ``Medium blocks an immediate opponent win`` () =
    let game =
        playMoves
            [ position 1 0
              position 0 0
              position 2 0
              position 0 1 ]
        |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

    Assert.Equal(Ok(position 0 2), MediumStrategy.chooseMove (fun _ -> 0) game)

[<Fact>]
let ``Hard takes center then prioritizes corners and edges`` () =
    let emptyGame = Game.newGame Human Human
    Assert.Equal(Ok(position 1 1), HardStrategy.chooseMove (fun _ -> 0) emptyGame)

    let cornerGame =
        playMoves
            [ position 0 1
              position 1 1
              position 2 0
              position 2 2 ]
        |> Result.defaultWith (fun error -> failwithf "Unexpected move error: %A" error)

    Assert.Equal(Ok(position 0 0), HardStrategy.chooseMove (fun _ -> 0) cornerGame)

[<Fact>]
let ``Extreme chooses only a legal move on an empty board`` () =
    let game = Game.newGame Human Human

    match ExtremeStrategy.chooseMove (fun _ -> 0) game with
    | Ok move -> Assert.Contains(move, Board.availableMoves game.Board)
    | Error error -> Assert.Fail($"Unexpected strategy error: {error}")
