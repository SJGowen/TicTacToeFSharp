# TicTacToeFSharp

An F#-first functional version of [TicTacToe](https://github.com/SJGowen/TicTacToe), built in small learning-focused steps. The original is a Blazor WebAssembly game with human/computer players and Easy, Medium, Hard, and Extreme AI.

## Learning path

1. **Functional game domain** — model pieces, cells, players, and outcomes with discriminated unions; keep the board immutable; report invalid moves with `Result`.
2. **Computer strategies** — add Easy, Medium, Hard, and Extreme strategies as functions over game state, making randomness explicit and tests repeatable.
3. **Bolero UI** — build an F#-first browser interface with the same player selection, board, turn/status messages, and restart behavior.

Each step will be implemented and explained before moving on.

## Current step: Medium strategy

The core has no UI or third-party package dependencies yet. Easy chooses from the legal moves using an injected chooser function. Medium reuses the same functional pattern, but first searches for an immediate win, then an opponent block, and finally uses the injected fallback chooser.

With the .NET 10 SDK:

```sh
dotnet build src/TicTacToe.Core/TicTacToe.Core.fsproj
dotnet fsi scripts/DomainChecks.fsx
```

The check script covers the domain rules and Easy strategy, including invalid chooser results and finished games. It uses F# Interactive so we can exercise these steps without adding a test-framework dependency.
