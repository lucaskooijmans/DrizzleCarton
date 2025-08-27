module DrizzleCarton.Application

// Application layer - orchestrates domain logic with infrastructure
// This layer defines interfaces for dependency inversion and implements use cases
// It acts as a boundary between the pure domain logic and external concerns

open DrizzleCarton.Domain

// Result computation expression for cleaner error handling
type ResultBuilder() =
    member _.Bind(result, f) = Result.bind f result
    member _.Return(value) = Ok value
    member _.ReturnFrom(result) = result

let result = ResultBuilder()

// Application layer error types (abstraction over domain errors)
// These provide a cleaner interface for the web layer
type ApplicationError =
    | UserNotFoundError of int
    | EntryNotFoundError of int
    | InvalidUsernameError of string
    | InvalidQuotaError of string
    | InvalidEntryNameError of string
    | InvalidEntrySizeError of string
    | QuotaExceededError of current: int * limit: int
    | ParentNotFolderError of int

// Convert domain errors to application errors (pure function)
module ErrorConversions =
    let domainToApplication (error: DomainError) : ApplicationError =
        match error with
        | UserNotFound (UserId id) -> UserNotFoundError id
        | EntryNotFound (EntryId id) -> EntryNotFoundError id
        | InvalidUsername msg -> InvalidUsernameError msg
        | InvalidQuota msg -> InvalidQuotaError msg
        | InvalidEntryName msg -> InvalidEntryNameError msg
        | InvalidEntrySize msg -> InvalidEntrySizeError msg
        | QuotaExceeded (current, limit) -> QuotaExceededError (current, limit)
        | ParentNotFolder (EntryId id) -> ParentNotFolderError id

// Data access types - simple tuples matching database structure
type UserRow = int * string * int * int
type EntryRow = int * string * int option * string * int

/// Repository interfaces - defined in Application layer for Dependency Inversion Principle
/// Infrastructure layer will implement these interfaces
/// This ensures the Application layer doesn't depend on Infrastructure details
type IUserRepository =
    abstract member GetById: UserId -> Result<UserRow option, DomainError>
    abstract member GetAll: unit -> Result<UserRow list, DomainError>
    abstract member Add: string * int * int -> Result<UserRow, DomainError>
    abstract member Update: int * string * int * int -> Result<UserRow, DomainError>

type IEntryRepository =
    abstract member GetById: EntryId -> Result<EntryRow option, DomainError>
    abstract member GetByParent: EntryId -> Result<EntryRow list, DomainError>
    abstract member GetAll: unit -> Result<EntryRow list, DomainError>
    abstract member Add: string * int option * string * int -> Result<EntryRow, DomainError>

// Pure conversion functions between database tuples and domain entities
module Conversions =
    
    let userRowToDomain ((id, username, quota, rootFolder): UserRow) : Result<User, DomainError> =
        result {
            let! domainUsername = Username.create username |> Result.mapError InvalidUsername
            let! domainQuota = Quota.create quota |> Result.mapError InvalidQuota
            return {
                Id = UserId id
                Username = domainUsername
                Quota = domainQuota
                RootFolder = EntryId rootFolder
            }
        }
    
    let userToRow (user: User) : UserRow =
        let (UserId id) = user.Id
        let (EntryId rootFolder) = user.RootFolder
        (id, Username.value user.Username, Quota.value user.Quota, rootFolder)
    
    let entryRowToDomain ((id, name, parent, kind, size): EntryRow) : Result<Entry, DomainError> =
        result {
            let! domainName = EntryName.create name |> Result.mapError InvalidEntryName
            let! domainKind = EntryKind.fromString kind |> Result.mapError (fun _ -> InvalidEntryName $"Invalid kind: {kind}")
            let! domainSize = EntrySize.create domainKind size |> Result.mapError InvalidEntrySize
            return {
                Id = EntryId id
                Name = domainName
                Parent = parent |> Option.map EntryId
                Kind = domainKind
                Size = domainSize
            }
        }
    
    let entryToRow (entry: Entry) : EntryRow =
        let (EntryId id) = entry.Id
        let parentId = entry.Parent |> Option.map (fun (EntryId pid) -> pid)
        (id, EntryName.value entry.Name, parentId, EntryKind.toString entry.Kind, EntrySize.value entry.Size)

// Application services (orchestrate domain logic with infrastructure)
type UserService(userRepo: IUserRepository, entryRepo: IEntryRepository) =
    
    member _.GetUser(userId: UserId) : Result<User, DomainError> =
        result {
            let! userRowOpt = userRepo.GetById(userId)
            match userRowOpt with
            | Some userRow -> 
                return! Conversions.userRowToDomain userRow
            | None -> 
                return! Error (UserNotFound userId)
        }
    
    // Application layer method - works with primitives
    member this.GetUserById(userId: int) : Result<User, ApplicationError> =
        this.GetUser(UserId userId)
        |> Result.mapError ErrorConversions.domainToApplication
    
    member _.GetAllUsers() : Result<User list, DomainError> =
        result {
            let! userRows = userRepo.GetAll()
            let users = 
                userRows 
                |> List.map Conversions.userRowToDomain
                |> List.choose (function Ok user -> Some user | Error _ -> None)
            return users
        }
    
    // Application layer method
    member this.GetAllUsersApp() : Result<User list, ApplicationError> =
        this.GetAllUsers()
        |> Result.mapError ErrorConversions.domainToApplication
    
    member _.CreateUser(username: string, quota: int) : Result<User, DomainError> =
        result {
            // First create and validate the domain types
            let! domainUsername = Username.create username |> Result.mapError InvalidUsername
            let! domainQuota = Quota.create quota |> Result.mapError InvalidQuota
            
            // Create root folder first
            let rootName = EntryName.value (EntryName.createRoot())
            let! rootRow = entryRepo.Add(rootName, None, "folder", 0)
            let (rootId, _, _, _, _) = rootRow
            
            // Now create user
            let! userRow = userRepo.Add(Username.value domainUsername, Quota.value domainQuota, rootId)
            
            return! Conversions.userRowToDomain userRow
        }
    
    // Application layer method
    member this.CreateUserApp(username: string, quota: int) : Result<User, ApplicationError> =
        this.CreateUser(username, quota)
        |> Result.mapError ErrorConversions.domainToApplication
    
    member this.UpdateUsername(userId: UserId, newUsername: string) : Result<User, DomainError> =
        result {
            let! domainUsername = Username.create newUsername |> Result.mapError InvalidUsername
            let! currentUser = this.GetUser(userId)
            
            let (UserId id) = userId
            let (EntryId rootFolder) = currentUser.RootFolder
            let! userRow = userRepo.Update(id, Username.value domainUsername, Quota.value currentUser.Quota, rootFolder)
            
            return! Conversions.userRowToDomain userRow
        }
    
    // Application layer method
    member this.UpdateUsernameApp(userId: int, newUsername: string) : Result<User, ApplicationError> =
        this.UpdateUsername(UserId userId, newUsername)
        |> Result.mapError ErrorConversions.domainToApplication

type EntryService(userRepo: IUserRepository, entryRepo: IEntryRepository) =
    
    member _.GetEntry(entryId: EntryId) : Result<Entry, DomainError> =
        result {
            let! entryRowOpt = entryRepo.GetById(entryId)
            match entryRowOpt with
            | Some entryRow -> 
                return! Conversions.entryRowToDomain entryRow
            | None -> 
                return! Error (EntryNotFound entryId)
        }
    
    // Application layer method
    member this.GetEntryById(entryId: int) : Result<Entry, ApplicationError> =
        this.GetEntry(EntryId entryId)
        |> Result.mapError ErrorConversions.domainToApplication
    
    member _.GetSubentries(parentId: EntryId) : Result<Entry list, DomainError> =
        result {
            let! entryRows = entryRepo.GetByParent(parentId)
            let entries = 
                entryRows 
                |> List.map Conversions.entryRowToDomain
                |> List.choose (function Ok entry -> Some entry | Error _ -> None)
            return entries
        }
    
    // Application layer method
    member this.GetSubentriesById(parentId: int) : Result<Entry list, ApplicationError> =
        this.GetSubentries(EntryId parentId)
        |> Result.mapError ErrorConversions.domainToApplication
    
    member _.GetAllEntries() : Result<Entry list, DomainError> =
        result {
            let! entryRows = entryRepo.GetAll()
            let entries = 
                entryRows 
                |> List.map Conversions.entryRowToDomain
                |> List.choose (function Ok entry -> Some entry | Error _ -> None)
            return entries
        }

/// Use case implementations - these orchestrate domain logic with infrastructure
/// Each use case represents a specific business operation

/// Use Case 1: Create a new folder inside a user's directory structure
/// Validates user exists, parent is a folder, and folder name is valid
type CreateFolderUseCase(userService: UserService, entryService: EntryService, entryRepo: IEntryRepository) =
    
    member _.Execute(userId: UserId, parentId: EntryId, folderName: string) : Result<Entry, DomainError> =
        result {
            // Validate user exists
            let! user = userService.GetUser(userId)
            
            // Validate parent exists and is a folder
            let! parent = entryService.GetEntry(parentId)
            do! match parent.Kind with
                | Folder -> Ok ()
                | File -> Error (ParentNotFolder parentId)
            
            // Validate folder name
            let! domainName = EntryName.create folderName |> Result.mapError InvalidEntryName
            
            // Create folder
            let (EntryId parentIdInt) = parentId
            let! entryRow = entryRepo.Add(EntryName.value domainName, Some parentIdInt, "folder", 0)
            
            return! Conversions.entryRowToDomain entryRow
        }
    
    // Application layer method
    member this.ExecuteApp(userId: int, parentId: int, folderName: string) : Result<Entry, ApplicationError> =
        this.Execute(UserId userId, EntryId parentId, folderName)
        |> Result.mapError ErrorConversions.domainToApplication

/// Use Case 2: Get user's quota information (used bytes vs total quota)
/// Calculates total storage used by traversing user's file structure
type GetUserQuotaUseCase(userService: UserService, entryService: EntryService) =
    
    member _.Execute(userId: UserId) : Result<int * int, DomainError> =
        result {
            let! user = userService.GetUser(userId)
            let! allEntries = entryService.GetAllEntries()
            
            let totalUsed = DomainServices.calculateTotalSize allEntries user.RootFolder
            let quotaLimit = Quota.value user.Quota
            
            return (totalUsed, quotaLimit)
        }
    
    // Application layer method
    member this.ExecuteApp(userId: int) : Result<int * int, ApplicationError> =
        this.Execute(UserId userId)
        |> Result.mapError ErrorConversions.domainToApplication

/// Use Case 3: Find the largest file in a user's storage
/// Returns the file with the highest size, or None if only folders exist
type GetLargestFileUseCase(userService: UserService, entryService: EntryService) =
    
    member _.Execute(userId: UserId) : Result<Entry option, DomainError> =
        result {
            let! user = userService.GetUser(userId)
            let! allEntries = entryService.GetAllEntries()
            
            let largestFile = DomainServices.findLargestFile allEntries user.RootFolder
            return largestFile
        }
    
    // Application layer method
    member this.ExecuteApp(userId: int) : Result<Entry option, ApplicationError> =
        this.Execute(UserId userId)
        |> Result.mapError ErrorConversions.domainToApplication

/// Use Case 4: Create a new file with quota validation
/// Validates parent is folder, file is valid, and quota won't be exceeded
type CreateFileUseCase(userService: UserService, entryService: EntryService, entryRepo: IEntryRepository) =
    
    member _.Execute(userId: UserId, parentId: EntryId, fileName: string, fileSize: int) : Result<Entry, DomainError> =
        result {
            // Validate user exists
            let! user = userService.GetUser(userId)
            
            // Validate parent exists and is a folder
            let! parent = entryService.GetEntry(parentId)
            do! match parent.Kind with
                | Folder -> Ok ()
                | File -> Error (ParentNotFolder parentId)
            
            // Validate file name and size
            let! domainName = EntryName.create fileName |> Result.mapError InvalidEntryName
            let! domainSize = EntrySize.create File fileSize |> Result.mapError InvalidEntrySize
            
            // Check quota before creating file
            let! allEntries = entryService.GetAllEntries()
            let currentUsage = DomainServices.calculateTotalSize allEntries user.RootFolder
            do! DomainServices.validateQuotaForNewEntry currentUsage fileSize user.Quota
            
            // Create file
            let (EntryId parentIdInt) = parentId
            let! entryRow = entryRepo.Add(EntryName.value domainName, Some parentIdInt, "file", fileSize)
            
            return! Conversions.entryRowToDomain entryRow
        }
    
    // Application layer method
    member this.ExecuteApp(userId: int, parentId: int, fileName: string, fileSize: int) : Result<Entry, ApplicationError> =
        this.Execute(UserId userId, EntryId parentId, fileName, fileSize)
        |> Result.mapError ErrorConversions.domainToApplication

// DTOs for external interfaces (Web layer) - defined here to avoid Web->Domain dependency
type UserDto = {
    Id: int
    Username: string
    Quota: int
    RootFolder: int
}

type EntryDto = {
    Id: int
    Name: string
    Parent: int option
    Kind: string
    Size: int
}

type QuotaInfoDto = {
    UsedBytes: int
    TotalBytes: int
    PercentageUsed: float
}

// Application service factory
type ApplicationServices = {
    UserService: UserService
    EntryService: EntryService
    CreateFolderUseCase: CreateFolderUseCase
    CreateFileUseCase: CreateFileUseCase
    GetUserQuotaUseCase: GetUserQuotaUseCase
    GetLargestFileUseCase: GetLargestFileUseCase
}

// Application layer helper for building entry responses (to avoid domain dependencies in Web)
type EntriesResponse = {
    Entry: EntryDto
    Subentries: List<EntriesResponse>
}

// Conversion functions for DTOs (pure functions that handle Domain->DTO conversion)
module DtoConversions =
    
    let userToDto (user: User) : UserDto =
        let (UserId id) = user.Id
        let (EntryId rootFolder) = user.RootFolder
        {
            Id = id
            Username = Username.value user.Username
            Quota = Quota.value user.Quota
            RootFolder = rootFolder
        }
    
    let entryToDto (entry: Entry) : EntryDto =
        let (EntryId id) = entry.Id
        let parentId = entry.Parent |> Option.map (fun (EntryId pid) -> pid)
        {
            Id = id
            Name = EntryName.value entry.Name
            Parent = parentId
            Kind = EntryKind.toString entry.Kind
            Size = EntrySize.value entry.Size
        }
    
    let quotaInfoToDto (usedBytes: int, totalBytes: int) : QuotaInfoDto =
        let percentage = 
            if totalBytes = 0 then 0.0
            else (float usedBytes / float totalBytes) * 100.0
        {
            UsedBytes = usedBytes
            TotalBytes = totalBytes
            PercentageUsed = percentage
        }

module ApplicationHelpers =
    let rec buildEntryResponse (services: ApplicationServices) (entry: Entry): EntriesResponse =
        let subentries = 
            let (EntryId entryId) = entry.Id
            match services.EntryService.GetSubentriesById(entryId) with
            | Ok entries -> entries |> List.map (buildEntryResponse services)
            | Error _ -> []
        
        { Entry = DtoConversions.entryToDto entry
          Subentries = subentries }

module ApplicationServices =
    
    let create (userRepo: IUserRepository) (entryRepo: IEntryRepository) =
        let userService = UserService(userRepo, entryRepo)
        let entryService = EntryService(userRepo, entryRepo)
        
        {
            UserService = userService
            EntryService = entryService
            CreateFolderUseCase = CreateFolderUseCase(userService, entryService, entryRepo)
            CreateFileUseCase = CreateFileUseCase(userService, entryService, entryRepo)
            GetUserQuotaUseCase = GetUserQuotaUseCase(userService, entryService)
            GetLargestFileUseCase = GetLargestFileUseCase(userService, entryService)
        }
