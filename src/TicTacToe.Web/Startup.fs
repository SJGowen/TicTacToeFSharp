namespace TicTacToe.Web

open Microsoft.AspNetCore.Components.WebAssembly.Hosting

module Startup =
    [<EntryPoint>]
    let main args =
        let builder = WebAssemblyHostBuilder.CreateDefault(args)
        builder.RootComponents.Add<Main.App>("#main")
        builder.Build().RunAsync() |> ignore
        0
