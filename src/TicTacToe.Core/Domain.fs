namespace TicTacToe.Core

type Piece =
    | X
    | O

type Cell =
    | Empty
    | Occupied of Piece

type Position =
    { Row: int
      Column: int }

type Difficulty =
    | Easy
    | Medium
    | Hard
    | Extreme

type PlayerType =
    | Human
    | Computer of Difficulty

type Outcome =
    | InProgress
    | Draw
    | Won of piece: Piece * line: Position list

type MoveError =
    | OutOfBounds of Position
    | OccupiedPosition of Position
    | GameAlreadyComplete

type Board = private Board of Cell list

type Game =
    { Board: Board
      CurrentPlayer: Piece
      PlayerX: PlayerType
      PlayerO: PlayerType }

module Board =
    [<Literal>]
    let size = 3

    let private winningLines =
        [ [ { Row = 0; Column = 0 }; { Row = 0; Column = 1 }; { Row = 0; Column = 2 } ]
          [ { Row = 1; Column = 0 }; { Row = 1; Column = 1 }; { Row = 1; Column = 2 } ]
          [ { Row = 2; Column = 0 }; { Row = 2; Column = 1 }; { Row = 2; Column = 2 } ]
          [ { Row = 0; Column = 0 }; { Row = 1; Column = 0 }; { Row = 2; Column = 0 } ]
          [ { Row = 0; Column = 1 }; { Row = 1; Column = 1 }; { Row = 2; Column = 1 } ]
          [ { Row = 0; Column = 2 }; { Row = 1; Column = 2 }; { Row = 2; Column = 2 } ]
          [ { Row = 0; Column = 0 }; { Row = 1; Column = 1 }; { Row = 2; Column = 2 } ]
          [ { Row = 0; Column = 2 }; { Row = 1; Column = 1 }; { Row = 2; Column = 0 } ] ]

    let empty = Board(List.replicate (size * size) Empty)

    let private isValidPosition position =
        position.Row >= 0
        && position.Row < size
        && position.Column >= 0
        && position.Column < size

    let private index position = position.Row * size + position.Column

    let private cellAtUnchecked position (Board cells) = List.item (index position) cells

    let cellAt position board =
        if isValidPosition position then
            Ok(cellAtUnchecked position board)
        else
            Error(OutOfBounds position)

    let availableMoves board =
        [ for row in 0 .. size - 1 do
              for column in 0 .. size - 1 do
                  let position = { Row = row; Column = column }

                  if cellAtUnchecked position board = Empty then
                      yield position ]

    let tryPlace position piece (Board cells) =
        if not (isValidPosition position) then
            Error(OutOfBounds position)
        elif List.item (index position) cells <> Empty then
            Error(OccupiedPosition position)
        else
            let updatedCells =
                cells
                |> List.mapi (fun cellIndex cell ->
                    if cellIndex = index position then Occupied piece else cell)

            Ok(Board updatedCells)

    let winningLine board =
        winningLines
        |> List.tryPick (fun line ->
            match line |> List.map (fun position -> cellAtUnchecked position board) with
            | [ Occupied first; Occupied second; Occupied third ]
                when first = second && second = third ->
                Some(first, line)
            | _ -> None)

    let outcome board =
        match winningLine board with
        | Some(piece, line) -> Won(piece, line)
        | None when availableMoves board |> List.isEmpty -> Draw
        | None -> InProgress

module Game =
    let newGame playerX playerO =
        { Board = Board.empty
          CurrentPlayer = X
          PlayerX = playerX
          PlayerO = playerO }

    let play position game =
        match Board.outcome game.Board with
        | InProgress ->
            Board.tryPlace position game.CurrentPlayer game.Board
            |> Result.map (fun board ->
                { game with
                    Board = board
                    CurrentPlayer =
                        match game.CurrentPlayer with
                        | X -> O
                        | O -> X })
        | Draw
        | Won _ -> Error GameAlreadyComplete
