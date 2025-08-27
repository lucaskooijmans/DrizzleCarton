module DrizzleCarton.Domain

// Domain layer - contains core business logic and domain entities
// This layer has no dependencies on other layers and contains only pure functions
// All business rules and invariants are enforced here through the type system

// Domain identifiers - strongly typed to prevent mixing up IDs
type UserId = UserId of int
type EntryId = EntryId of int

// Username with business invariants enforced through smart constructor
type Username = private Username of string

module Username =
    /// Creates a valid username, enforcing business rules:
    /// - Cannot be empty or whitespace
    /// - Cannot contain spaces  
    /// - Cannot contain "drizzle" or "carton" (case insensitive)
    let create (value: string) =
        if System.String.IsNullOrWhiteSpace(value) then
            Error "Username cannot be empty"
        elif value.Contains(" ") then
            Error "Username cannot contain spaces"
        elif value.ToLower().Contains("drizzle") || value.ToLower().Contains("carton") then
            Error "Username cannot contain 'drizzle' or 'carton'"
        else
            Ok (Username value)
    
    /// Extracts the string value from a valid Username
    let value (Username username) = username

// Quota with business invariants enforced through smart constructor
type Quota = private Quota of int

module Quota =
    let minQuota = 1024 * 1024 // 1 MB
    let maxQuota = 1024 * 1024 * 1024 // 1 GB
    
    /// Creates a valid quota, enforcing business rules:
    /// - Must be between 1MB and 1GB inclusive
    let create (value: int) =
        if value < minQuota then
            Error $"Quota must be at least {minQuota} bytes"
        elif value > maxQuota then
            Error $"Quota cannot exceed {maxQuota} bytes"
        else
            Ok (Quota value)
    
    /// Extracts the int value from a valid Quota
    let value (Quota quota) = quota

// Entry name with business invariants enforced through smart constructor  
type EntryName = private EntryName of string

module EntryName =
    /// Creates a valid entry name, enforcing business rules:
    /// - Cannot be empty or whitespace
    /// - Cannot contain forward slashes (/) or backslashes (\)
    let create (value: string) =
        if System.String.IsNullOrWhiteSpace(value) then
            Error "Entry name cannot be empty"
        elif value.Contains("/") || value.Contains("\\") then
            Error "Entry name cannot contain slashes or backslashes"
        else
            Ok (EntryName value)
    
    /// Extracts the string value from a valid EntryName
    let value (EntryName name) = name
    
    /// Creates the special root folder name "files" (always valid)
    let createRoot () = EntryName "files"

// Entry type - discriminated union ensures type safety
type EntryKind = 
    | Folder
    | File

module EntryKind =
    /// Converts EntryKind to database representation
    let toString = function
        | Folder -> "folder"
        | File -> "file"
    
    /// Parses database representation to EntryKind
    let fromString = function
        | "folder" -> Ok Folder
        | "file" -> Ok File
        | other -> Error $"Invalid entry kind: {other}"

// Entry size with business invariants based on entry type
type EntrySize = private EntrySize of int

module EntrySize =
    /// Creates a valid entry size, enforcing business rules:
    /// - Folders must have size 0
    /// - Files must have size > 0
    /// - Size cannot be negative
    let create (kind: EntryKind) (value: int) =
        match kind with
        | Folder when value <> 0 -> Error "Folders must have size 0"
        | File when value <= 0 -> Error "Files must have size greater than 0"
        | _ when value < 0 -> Error "Size cannot be negative"
        | _ -> Ok (EntrySize value)
    
    /// Extracts the int value from a valid EntrySize
    let value (EntrySize size) = size
    /// Zero size constant (for folders)
    let zero = EntrySize 0

// Domain entities - immutable records representing core business concepts
type User = {
    Id: UserId
    Username: Username
    Quota: Quota
    RootFolder: EntryId
}

type Entry = {
    Id: EntryId
    Name: EntryName
    Parent: EntryId option
    Kind: EntryKind
    Size: EntrySize
}

// Domain errors - comprehensive error model for business rule violations
// Discriminated union
type DomainError =
    | UserNotFound of UserId
    | EntryNotFound of EntryId
    | InvalidUsername of string
    | InvalidQuota of string
    | InvalidEntryName of string
    | InvalidEntrySize of string
    | QuotaExceeded of current: int * limit: int
    | ParentNotFolder of EntryId

// Domain services - pure functions implementing core business logic
module DomainServices =
    
    /// Calculates total storage used by a user (pure function)
    /// Recursively traverses the folder structure to sum file sizes
    let calculateTotalSize (entries: Entry list) (rootId: EntryId) : int =
        let rec loop acc entryId =
            entries
            |> List.filter (fun e -> e.Parent = Some entryId)
            |> List.fold (fun total entry ->
                let entrySize = EntrySize.value entry.Size
                let childrenSize = loop 0 entry.Id
                total + entrySize + childrenSize
            ) acc
        
        loop 0 rootId
    
    /// Finds the largest file in a user's storage (pure function)
    /// Returns None if no files exist (only folders)
    let findLargestFile (entries: Entry list) (rootId: EntryId) : Entry option =
        let rec collectFiles acc entryId =
            let children = entries |> List.filter (fun e -> e.Parent = Some entryId)
            children
            |> List.fold (fun files entry ->
                match entry.Kind with
                | File -> entry :: files
                | Folder -> collectFiles files entry.Id
            ) acc
        
        let allFiles = collectFiles [] rootId
        allFiles
        |> List.sortByDescending (fun e -> EntrySize.value e.Size)
        |> List.tryHead
    
    /// Validates if adding a new entry would exceed user quota (pure function)
    /// This business rule prevents users from uploading files that exceed their limit
    let validateQuotaForNewEntry (currentSize: int) (newEntrySize: int) (userQuota: Quota) : Result<unit, DomainError> =
        let quotaLimit = Quota.value userQuota
        if currentSize + newEntrySize > quotaLimit then
            Error (QuotaExceeded (currentSize + newEntrySize, quotaLimit))
        else
            Ok ()
