namespace TicTacToe.Web

open Elmish
open Bolero
open Bolero.Html
open TicTacToe.Core

type Model =
    { Game: Game
      Started: bool
      Notice: string option }

type Message =
    | SelectPlayer of Piece * PlayerType
    | Start
    | Stop
    | ClickSquare of Position

module Main =
    let private randomIndex count = System.Random.Shared.Next(count)

    let private isActive model =
        model.Started && Board.outcome model.Game.Board = InProgress

    let private playerType piece game =
        match piece with
        | X -> game.PlayerX
        | O -> game.PlayerO

    let private chooseComputerMove difficulty game =
        match difficulty with
        | Easy -> EasyStrategy.chooseMove randomIndex game
        | Medium -> MediumStrategy.chooseMove randomIndex game
        | Hard -> HardStrategy.chooseMove randomIndex game
        | Extreme -> ExtremeStrategy.chooseMove randomIndex game

    let private runComputerTurns game =
        let rec play remaining currentGame =
            match Board.outcome currentGame.Board with
            | Draw
            | Won _ -> Ok currentGame
            | InProgress when remaining = 0 -> Ok currentGame
            | InProgress ->
                match playerType currentGame.CurrentPlayer currentGame with
                | Human -> Ok currentGame
                | Computer difficulty ->
                    chooseComputerMove difficulty currentGame
                    |> Result.mapError (sprintf "Computer could not choose a move: %A")
                    |> Result.bind (fun position ->
                        Game.play position currentGame
                        |> Result.mapError (sprintf "Computer move was rejected: %A"))
                    |> Result.bind (play (remaining - 1))

        play 9 game

    let private emptyModel =
        { Game = Game.newGame Human Human
          Started = false
          Notice = None }

    let private update message model =
        match message with
        | SelectPlayer(piece, player) when not (isActive model) ->
            let game =
                match piece with
                | X -> Game.newGame player model.Game.PlayerO
                | O -> Game.newGame model.Game.PlayerX player

            { model with Game = game; Notice = None }, Cmd.none
        | SelectPlayer _ -> model, Cmd.none
        | Start ->
            let game = Game.newGame model.Game.PlayerX model.Game.PlayerO

            match runComputerTurns game with
            | Ok nextGame ->
                { model with Game = nextGame; Started = true; Notice = None }, Cmd.none
            | Error error ->
                { model with Game = game; Started = false; Notice = Some error }, Cmd.none
        | Stop ->
            { model with
                Game = Game.newGame model.Game.PlayerX model.Game.PlayerO
                Started = false
                Notice = None },
            Cmd.none
        | ClickSquare position when isActive model ->
            match playerType model.Game.CurrentPlayer model.Game with
            | Computer _ -> model, Cmd.none
            | Human ->
                match Game.play position model.Game with
                | Error error ->
                    { model with Notice = Some(sprintf "That move is not allowed: %A" error) }, Cmd.none
                | Ok game ->
                    match runComputerTurns game with
                    | Ok nextGame ->
                        { model with Game = nextGame; Notice = None }, Cmd.none
                    | Error error ->
                        { model with Game = game; Notice = Some error }, Cmd.none
        | ClickSquare _ -> model, Cmd.none

    let private difficultyName = function
        | Easy -> "Easy"
        | Medium -> "Medium"
        | Hard -> "Hard"
        | Extreme -> "Extreme"

    let private playerName = function
        | Human -> "Human"
        | Computer difficulty -> $"Computer {difficultyName difficulty}"

    let private playerChoices =
        [ Human
          Computer Easy
          Computer Medium
          Computer Hard
          Computer Extreme ]

    let private playerSelector piece selected started dispatch =
        let pieceName =
            match piece with
            | X -> "X"
            | O -> "O"

        div {
            attr.``class`` "player-selector"
            h2 { $"Player {pieceName}" }
            div {
                attr.``class`` "player-options"
                for choice in playerChoices do
                    button {
                        attr.``type`` "button"
                        attr.``class`` (if choice = selected then "player-option selected" else "player-option")
                        attr.disabled started
                        on.click (fun _ -> dispatch (SelectPlayer(piece, choice)))
                        playerName choice
                    }
            }
        }

    let private squareLabel row column cell =
        let piece =
            match cell with
            | Empty -> "empty"
            | Occupied X -> "X"
            | Occupied O -> "O"

        $"Row {row + 1}, column {column + 1}: {piece}"

    let private view model dispatch =
        let game = model.Game
        let outcome = Board.outcome game.Board

        let status =
            match outcome with
            | Won(piece, _) -> $"{piece} wins!"
            | Draw -> "It's a draw!"
            | InProgress when isActive model -> $"{game.CurrentPlayer}'s turn"
            | InProgress -> "Choose players and start a game"

        div {
            attr.``class`` "app-shell"
            header {
                p { attr.``class`` "eyebrow"; "FUNCTIONAL F# / BOLERO" }
                h1 { "Tic Tac Toe" }
                p { attr.``class`` "subtitle"; "A pure, immutable game model with four computer strategies." }
            }

            section {
                attr.``class`` "player-panel"
                playerSelector X game.PlayerX (isActive model) dispatch
                playerSelector O game.PlayerO (isActive model) dispatch
            }

            p {
                attr.``class`` "status"
                attr.aria "live" "polite"
                status
            }

            match model.Notice with
            | Some notice -> p { attr.``class`` "notice"; "role" => "alert"; notice }
            | None -> empty ()

            div {
                attr.``class`` "board"
                "role" => "group"
                attr.aria "label" "Tic Tac Toe board"
                for row in 0 .. Board.size - 1 do
                    div {
                        attr.``class`` "board-row"
                        for column in 0 .. Board.size - 1 do
                            let position = { Row = row; Column = column }
                            let cell =
                                Board.cellAt position game.Board
                                |> Result.defaultWith (fun error -> invalidOp $"Board rendering failed: {error}")
                            let pieceClass =
                                match cell with
                                | Empty -> "empty"
                                | Occupied X -> "piece-x"
                                | Occupied O -> "piece-o"

                            button {
                                attr.``type`` "button"
                                attr.``class`` $"square {pieceClass}"
                                attr.aria "label" (squareLabel row column cell)
                                attr.disabled (not (isActive model))
                                on.click (fun _ -> dispatch (ClickSquare position))
                                match cell with
                                | Empty -> ""
                                | Occupied X -> "X"
                                | Occupied O -> "O"
                            }
                    }
            }

            div {
                attr.``class`` "controls"
                if isActive model then
                    button {
                        attr.``type`` "button"
                        attr.``class`` "primary-button"
                        on.click (fun _ -> dispatch Stop)
                        "Stop Game"
                    }
                else
                    button {
                        attr.``type`` "button"
                        attr.``class`` "primary-button"
                        on.click (fun _ -> dispatch Start)
                        if model.Started then "Play Again" else "Start Game"
                    }
            }
        }

    type App() =
        inherit ProgramComponent<Model, Message>()

        override _.Program =
            Program.mkProgram (fun _ -> emptyModel, Cmd.none) update view
