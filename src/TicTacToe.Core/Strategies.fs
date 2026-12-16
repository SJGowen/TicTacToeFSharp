namespace TicTacToe.Core

type StrategyError =
    | GameFinished
    | NoLegalMoves
    | InvalidChoiceIndex of index: int * moveCount: int

module EasyStrategy =
    let chooseMove chooseIndex game =
        match Board.outcome game.Board with
        | Draw
        | Won _ -> Error GameFinished
        | InProgress ->
            let moves = Board.availableMoves game.Board

            match moves with
            | [] -> Error NoLegalMoves
            | _ ->
                let index = chooseIndex moves.Length

                if index < 0 || index >= moves.Length then
                    Error(InvalidChoiceIndex(index, moves.Length))
                else
                    Ok(List.item index moves)

module MediumStrategy =
    let private opponent piece =
        match piece with
        | X -> O
        | O -> X

    let private findWinningMove piece game =
        Board.availableMoves game.Board
        |> List.tryFind (fun position ->
            match Board.tryPlace position piece game.Board with
            | Ok board ->
                match Board.outcome board with
                | Won(winningPiece, _) -> winningPiece = piece
                | Draw
                | InProgress -> false
            | Error _ -> false)

    let chooseMove chooseIndex game =
        match Board.outcome game.Board with
        | Draw
        | Won _ -> Error GameFinished
        | InProgress ->
            let moves = Board.availableMoves game.Board

            match moves with
            | [] -> Error NoLegalMoves
            | _ ->
                match findWinningMove game.CurrentPlayer game with
                | Some position -> Ok position
                | None ->
                    match findWinningMove (opponent game.CurrentPlayer) game with
                    | Some position -> Ok position
                    | None ->
                        let index = chooseIndex moves.Length

                        if index < 0 || index >= moves.Length then
                            Error(InvalidChoiceIndex(index, moves.Length))
                        else
                            Ok(List.item index moves)
