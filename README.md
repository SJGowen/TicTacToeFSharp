# TicTacToeFSharp

An F#-first functional version of [TicTacToe](https://github.com/SJGowen/TicTacToe), built in small learning-focused steps. The original is a Blazor WebAssembly game with human/computer players and Easy, Medium, Hard, and Extreme AI.

## Learning path

1. **Functional game domain** — model pieces, cells, players, and outcomes with discriminated unions; keep the board immutable; report invalid moves with `Result`.
2. **Computer strategies** — add Easy, Medium, Hard, and Extreme strategies as functions over game state, making randomness explicit and tests repeatable.
3. **Bolero UI and GitHub Pages** — build an F#-first browser interface and publish its compiled static files to a `gh-pages` branch.

Each step will be implemented and explained before moving on.

## Current step: Bolero UI and GitHub Pages

The F# WebAssembly app uses Bolero and the existing pure game core. It has human and computer players across all four difficulty levels. The GitHub Actions workflow runs tests, publishes the app, and pushes the generated static files to `gh-pages`.

With the .NET 11 SDK:

```sh
dotnet test
dotnet run --project src/TicTacToe.Web/TicTacToe.Web.fsproj
```

The hosted app will be available at <https://sjgowen.github.io/TicTacToeFSharp/>.
