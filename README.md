# TicTacToeFSharp

An F#-first functional version of [TicTacToe](https://github.com/SJGowen/TicTacToe), built in small learning-focused steps. The original is a Blazor WebAssembly game with human/computer players and Easy, Medium, Hard, and Extreme AI.

## Learning path

1. **Functional game domain** — model pieces, cells, players, and outcomes with discriminated unions; keep the board immutable; report invalid moves with `Result`.
2. **Computer strategies** — add Easy, Medium, Hard, and Extreme strategies as functions over game state, making randomness explicit and tests repeatable.
3. **Bolero UI** — build an F#-first browser interface with the same player selection, board, turn/status messages, and restart behavior.

Each step will be implemented and explained before moving on.

## Current step: the domain

The core has no UI or third-party package dependencies yet. Board updates return a new board, so a previously-held game state cannot be changed by a later move.

With the .NET 10 SDK:

```sh
dotnet build src/TicTacToe.Core/TicTacToe.Core.fsproj
dotnet fsi scripts/DomainChecks.fsx
```

The check script covers legal moves, invalid moves, winning, and immutability. It uses F# Interactive so we can exercise the first domain slice without adding a test-framework dependency.
