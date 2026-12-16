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
