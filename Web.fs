module DrizzleCarton.Web

open Giraffe
open DrizzleCarton.Application
open Thoth.Json.Net

/// JSON serialization helper - converts data to JSON HTTP response
let json<'T> (x : 'T): HttpHandler =
    let encoded = Encode.Auto.toString(4, x)
    setHttpHeader "Content-Type" "application/json"
        >=> setBodyFromString encoded

/// JSON deserialization helper
let fromJson<'T> = Decode.Auto.fromString<'T>

// Request DTOs for JSON deserialization (Web layer responsibility)
type CreateFolderDto = {
    Name: string
    ParentId: int
}

type CreateUserDto = {
    Name: string
    Quota: int
}

type CreateFileDto = {
    Name: string
    ParentId: int
    Size: int
}

// Helper to handle application errors (pure function)
let handleApplicationError (error: ApplicationError) : HttpHandler =
    match error with
    | UserNotFoundError id -> RequestErrors.NOT_FOUND $"User {id} not found"
    | EntryNotFoundError id -> RequestErrors.NOT_FOUND $"Entry {id} not found"
    | InvalidUsernameError msg -> RequestErrors.BAD_REQUEST $"Invalid username: {msg}"
    | InvalidQuotaError msg -> RequestErrors.BAD_REQUEST $"Invalid quota: {msg}"
    | InvalidEntryNameError msg -> RequestErrors.BAD_REQUEST $"Invalid entry name: {msg}"
    | InvalidEntrySizeError msg -> RequestErrors.BAD_REQUEST $"Invalid entry size: {msg}"
    | QuotaExceededError (current, limit) -> RequestErrors.BAD_REQUEST $"Quota exceeded: {current} bytes would exceed limit of {limit} bytes"
    | ParentNotFolderError id -> RequestErrors.BAD_REQUEST $"Parent entry {id} is not a folder"

let users : HttpHandler =
    fun next ctx ->
        let services = ctx.GetService<ApplicationServices> ()
        match services.UserService.GetAllUsersApp() with
        | Ok users -> 
            users |> List.map Application.DtoConversions.userToDto |> json
        | Error err -> handleApplicationError err
        <| next <| ctx

let user (id : int) : HttpHandler =
    fun next ctx ->
        let services = ctx.GetService<ApplicationServices> ()
        match services.UserService.GetUserById(id) with
        | Ok user -> 
            Application.DtoConversions.userToDto user |> json
        | Error err -> handleApplicationError err
        <| next <| ctx

let renameUser (id : int) : HttpHandler =
    fun next ctx -> task {
        let services = ctx.GetService<ApplicationServices> ()
        let! encodedName = ctx.ReadBodyFromRequestAsync false
        match Decode.fromString Decode.string encodedName with
        | Error e ->
            return! RequestErrors.BAD_REQUEST (sprintf "%A" e) next ctx
        | Ok name ->
            match services.UserService.UpdateUsernameApp(id, name) with
            | Ok user -> return! json (Application.DtoConversions.userToDto user) next ctx
            | Error err -> return! handleApplicationError err next ctx
    }

let createUser : HttpHandler =
    fun next ctx -> task {
        let services = ctx.GetService<ApplicationServices> ()
        let! data = ctx.ReadBodyBufferedFromRequestAsync ()
        match fromJson<CreateUserDto> data with
        | Error e -> return! RequestErrors.BAD_REQUEST (sprintf "%s" e) next ctx
        | Ok u ->
            match services.UserService.CreateUserApp(u.Name, u.Quota) with
            | Ok user -> return! json (Application.DtoConversions.userToDto user) next ctx
            | Error err -> return! handleApplicationError err next ctx
    }

let entries (userId : int) : HttpHandler =
    fun next ctx -> task {
        let services = ctx.GetService<ApplicationServices> ()
        match services.UserService.GetUserById(userId) with
        | Error err -> return! handleApplicationError err next ctx
        | Ok user ->
            let userDto = Application.DtoConversions.userToDto user
            match services.EntryService.GetEntryById(userDto.RootFolder) with
            | Error err -> return! handleApplicationError err next ctx
            | Ok root ->
                let response = ApplicationHelpers.buildEntryResponse services root
                return! json response next ctx
    }

// New endpoints for the additional use cases
let createFolder (userId : int) : HttpHandler =
    fun next ctx -> task {
        let services = ctx.GetService<ApplicationServices> ()
        let! data = ctx.ReadBodyBufferedFromRequestAsync ()
        match fromJson<CreateFolderDto> data with
        | Error e -> return! RequestErrors.BAD_REQUEST (sprintf "%s" e) next ctx
        | Ok folderData ->
            match services.CreateFolderUseCase.ExecuteApp(userId, folderData.ParentId, folderData.Name) with
            | Ok entry -> return! json (Application.DtoConversions.entryToDto entry) next ctx
            | Error err -> return! handleApplicationError err next ctx
    }

let createFile (userId : int) : HttpHandler =
    fun next ctx -> task {
        let services = ctx.GetService<ApplicationServices> ()
        let! data = ctx.ReadBodyBufferedFromRequestAsync ()
        match fromJson<CreateFileDto> data with
        | Error e -> return! RequestErrors.BAD_REQUEST (sprintf "%s" e) next ctx
        | Ok fileData ->
            match services.CreateFileUseCase.ExecuteApp(userId, fileData.ParentId, fileData.Name, fileData.Size) with
            | Ok entry -> return! json (Application.DtoConversions.entryToDto entry) next ctx
            | Error err -> return! handleApplicationError err next ctx
    }

let getUserQuota (userId : int) : HttpHandler =
    fun next ctx ->
        let services = ctx.GetService<ApplicationServices> ()
        match services.GetUserQuotaUseCase.ExecuteApp(userId) with
        | Ok (usedBytes, totalBytes) -> 
            Application.DtoConversions.quotaInfoToDto (usedBytes, totalBytes) |> json
        | Error err -> handleApplicationError err
        <| next <| ctx

let getLargestFile (userId : int) : HttpHandler =
    fun next ctx ->
        let services = ctx.GetService<ApplicationServices> ()
        match services.GetLargestFileUseCase.ExecuteApp(userId) with
        | Ok (Some entry) -> 
            Application.DtoConversions.entryToDto entry |> json
        | Ok None -> 
            RequestErrors.NOT_FOUND "No files found for this user"
        | Error err -> handleApplicationError err
        <| next <| ctx


// dotnet build
// dotnet run
// ---
// pkill -f "dotnet.*DrizzleCarton" || true && lsof -ti:5000 | xargs kill -9 || true
let webApp : HttpHandler =
    choose [
        // curl -s http://localhost:5000/user | python3 -m json.tool
        GET >=> route "/user" >=> users

        
        
        // curl -s -X POST http://localhost:5000/user \
        // -H "Content-Type: application/json" \
        // -d '{"Name": "lucas", "Quota": 2000000}' | python3 -m json.tool
        POST >=> route "/user" >=> createUser

        
        
        // curl -s http://localhost:5000/user/4 | python3 -m json.tool
        GET
            >=> routef "/user/%i" user

        
        
        // curl -s -X PUT http://localhost:5000/user/4/username \
        // -H "Content-Type: application/json" \
        // -d '"lucas_updated"' | python3 -m json.tool
        PUT
            >=> routef "/user/%i/username" renameUser

        
        
        // curl -s http://localhost:5000/user/4/file | python3 -m json.tool
        GET
            >=> routef "/user/%i/file" entries

        
        
        // curl -s -X POST http://localhost:5000/user/4/folder \
        // -H "Content-Type: application/json" \
        // -d '{"Name": "MyNewFolder", "ParentId": 21}' | python3 -m json.tool
        POST
            >=> routef "/user/%i/folder" createFolder

        
        
        // curl -s -X POST http://localhost:5000/user/4/file \
        // -H "Content-Type: application/json" \
        // -d '{"Name": "document.txt", "ParentId": 21, "Size": 1000000}' | python3 -m json.tool
        POST
            >=> routef "/user/%i/file" createFile

        
        
        // curl -s http://localhost:5000/user/4/quota | python3 -m json.tool
        GET
            >=> routef "/user/%i/quota" getUserQuota

        // curl -s http://localhost:5000/user/4/largest-file | python3 -m json.tool
        GET
            >=> routef "/user/%i/largest-file" getLargestFile
            
    ]
