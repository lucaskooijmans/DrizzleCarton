module DrizzleCarton.Program
open Microsoft.AspNetCore.Builder
open Microsoft.AspNetCore.Hosting
open Microsoft.Extensions.Hosting
open Microsoft.Extensions.DependencyInjection
open Giraffe
open DrizzleCarton.Infrastructure
open DrizzleCarton.Application

let report<'T> (result : Result<'T, Infrastructure.Database.DatabaseError>) =
    match result with
    | Ok n -> printfn "%A" n
    | Error exn -> printfn "%A" exn

let databaseDemo () =
    let db = Infrastructure.Database.connect ()
    match Infrastructure.Database.users db with
    | Ok users ->
        List.iter (fun u -> printfn "%A" u) users
    | Error exn ->
        printfn "%A" exn

    report <| Infrastructure.Database.addUser db ("eleanor", 1024*1024*1024, 12)

/// Here routes are configured
let webApp : HttpHandler =
    choose [
       Web.webApp
    ]

let configureApp (app : IApplicationBuilder) =
    app.UseGiraffe webApp

let configureServices (services : IServiceCollection) =
    // Add Giraffe dependencies
    let db = Infrastructure.Database.connect()
    let (userRepo, entryRepo) = RepositoryFactory.createFromDatabase db
    let applicationServices = ApplicationServices.create userRepo entryRepo
    
    services.AddSingleton<ApplicationServices>(applicationServices) |> ignore
    services.AddGiraffe() |> ignore

[<EntryPoint>]
let main _ =
    Host.CreateDefaultBuilder()
        .ConfigureWebHostDefaults(
            fun webHostBuilder ->
                webHostBuilder
                    .Configure(configureApp)
                    .ConfigureServices configureServices
                    |> ignore)
        .Build()
        .Run()
    0
