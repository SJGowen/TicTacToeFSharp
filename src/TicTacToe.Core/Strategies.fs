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

module HardStrategy =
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

    let private positions positions game =
        positions
        |> List.filter (fun position ->
            match Board.cellAt position game.Board with
            | Ok Empty -> true
            | Ok(Occupied _)
            | Error _ -> false)

    let private chooseFrom available chooseIndex =
        match available with
        | [] -> None
        | moves ->
            let index = chooseIndex moves.Length

            if index >= 0 && index < moves.Length then
                Some(List.item index moves)
            else
                None

    let chooseMove chooseIndex game =
        match Board.outcome game.Board with
        | Draw
        | Won _ -> Error GameFinished
        | InProgress ->
            match Board.availableMoves game.Board with
            | [] -> Error NoLegalMoves
            | moves ->
                match findWinningMove game.CurrentPlayer game with
                | Some position -> Ok position
                | None ->
                    match findWinningMove (opponent game.CurrentPlayer) game with
                    | Some position -> Ok position
                    | None ->
                        let center = { Row = 1; Column = 1 }

                        match Board.cellAt center game.Board with
                        | Ok Empty -> Ok center
                        | _ ->
                            let corners =
                                [ { Row = 0; Column = 0 }
                                  { Row = 0; Column = 2 }
                                  { Row = 2; Column = 0 }
                                  { Row = 2; Column = 2 } ]

                            let edges =
                                [ { Row = 0; Column = 1 }
                                  { Row = 1; Column = 0 }
                                  { Row = 1; Column = 2 }
                                  { Row = 2; Column = 1 } ]

                            let opp = opponent game.CurrentPlayer

                            let diagonalThreat =
                                (Board.cellAt { Row = 0; Column = 0 } game.Board = Ok(Occupied opp)
                                 && Board.cellAt { Row = 2; Column = 2 } game.Board = Ok(Occupied opp))
                                ||
                                (Board.cellAt { Row = 0; Column = 2 } game.Board = Ok(Occupied opp)
                                 && Board.cellAt { Row = 2; Column = 0 } game.Board = Ok(Occupied opp))

                            let forkMove =
                                if Board.cellAt center game.Board = Ok(Occupied game.CurrentPlayer)
                                   && diagonalThreat then
                                    chooseFrom (positions edges game) chooseIndex
                                else
                                    None

                            match forkMove with
                            | Some position -> Ok position
                            | None ->
                                match chooseFrom (positions corners game) chooseIndex with
                                | Some position -> Ok position
                                | None ->
                                    match chooseFrom (positions edges game) chooseIndex with
                                    | Some position -> Ok position
                                    | None -> Error NoLegalMoves
