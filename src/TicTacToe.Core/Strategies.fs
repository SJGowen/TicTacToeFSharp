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

module ExtremeStrategy =
    let private opponent piece =
        match piece with
        | X -> O
        | O -> X

    let private boardKey board =
        [ for row in 0 .. Board.size - 1 do
              for column in 0 .. Board.size - 1 ->
                  match Board.cellAt { Row = row; Column = column } board with
                  | Ok Empty -> ' '
                  | Ok(Occupied X) -> 'X'
                  | Ok(Occupied O) -> 'O'
                  | Error _ -> '?' ]
        |> System.String.Concat

    let rec private minimax board turn computer depth memo =
        let key = boardKey board, turn, depth

        match Map.tryFind key memo with
        | Some score -> score, memo
        | None ->
            match Board.outcome board with
            | Won(winningPiece, _) ->
                let score =
                    if winningPiece = computer then 10 - depth
                    else depth - 10

                score, Map.add key score memo
            | Draw ->
                0, Map.add key 0 memo
            | InProgress ->
                let moves = Board.availableMoves board

                let rec evaluate remaining turn memo best =
                    match remaining with
                    | [] -> best, memo
                    | position :: rest ->
                        match Board.tryPlace position turn board with
                        | Error _ -> evaluate rest turn memo best
                        | Ok nextBoard ->
                            let nextMemoScore, nextMemo =
                                minimax nextBoard (opponent turn) computer (depth + 1) memo

                            let nextBest =
                                if turn = computer then max best nextMemoScore
                                else min best nextMemoScore

                            evaluate rest turn nextMemo nextBest

                let initialBest =
                    if turn = computer then System.Int32.MinValue
                    else System.Int32.MaxValue

                let score, nextMemo =
                    evaluate moves turn memo initialBest

                score, Map.add key score nextMemo

    let private terminalScore board computer =
        match Board.outcome board with
        | Won(winningPiece, _) ->
            if winningPiece = computer then Some(10)
            else Some(-10)
        | Draw -> Some 0
        | InProgress -> None

    let scoreMove board computer position =
        match Board.tryPlace position computer board with
        | Error error -> Error error
        | Ok nextBoard ->
            match terminalScore nextBoard computer with
            | Some score -> Ok score
            | None ->
                let score, _ =
                    minimax nextBoard (opponent computer) computer 1 Map.empty

                Ok score

    let chooseMove chooseIndex game =
        match Board.outcome game.Board with
        | Draw
        | Won _ -> Error GameFinished
        | InProgress ->
            let moves = Board.availableMoves game.Board

            match moves with
            | [] -> Error NoLegalMoves
            | _ ->
                let scoredMoves =
                    moves
                    |> List.choose (fun position ->
                        match scoreMove game.Board game.CurrentPlayer position with
                        | Ok score -> Some(position, score)
                        | Error _ -> None)

                match scoredMoves with
                | [] -> Error NoLegalMoves
                | _ ->
                    let bestScore =
                        scoredMoves
                        |> List.map snd
                        |> List.max

                    let bestMoves =
                        scoredMoves
                        |> List.filter (fun (_, score) -> score = bestScore)
                        |> List.map fst

                    let index = chooseIndex bestMoves.Length

                    if index < 0 || index >= bestMoves.Length then
                        Error(InvalidChoiceIndex(index, bestMoves.Length))
                    else
                        Ok(List.item index bestMoves)
