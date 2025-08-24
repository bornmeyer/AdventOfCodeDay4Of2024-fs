module FirstProblemSolver

open Shared

let mapCharacter (character:char) (currentLine:int) (list:char list) = 
    list |> List.indexed |> List.filter(fun (_, c) -> c = character ) |> List.map(fun (index, _) -> (index, currentLine)) 

let rec scanFor' (character:char) (currentLine:int) acc (puzzle:char list list) = 
    let mapper = mapCharacter character currentLine
    let values = (puzzle |> List.item(currentLine)) |> mapper
    
    if currentLine = (puzzle.Length - 1)  then
        (values @ acc) |> List.rev
    else
        scanFor' character (currentLine + 1) (values @ acc) puzzle

let scanFor character (puzzle: char list list) =
    scanFor' character 0 [] puzzle

let withinBoundaries x y row numberOfRows = 
    let rowWidth = 
        match row with
        | Some r -> (r |> List.length) - 1
        | None -> -1
    (x >= 0 && x <= rowWidth) && (y >= 0 && y <= numberOfRows)

[<TailCall>]
let rec check (term:char list) (puzzle:char list list) ((offsetX, offsetY):int*int) (acc:char list) ((x, y):int*int) =
    let tryGetColumn = fun r -> 
        match r with
        | Some row -> row |> List.tryItem(x)
        | None -> None
    let row =  puzzle |> List.tryItem(y)
    let currentChar = row |> tryGetColumn
    let newAcc = 
        match currentChar with
            | Some char' -> acc @ [char']
            | None -> acc

    if withinBoundaries (x + offsetX) (y + offsetY) row ((puzzle |> List.length) - 1) && ((newAcc |> List.length) < (term |> List.length)) then 
       check term puzzle (offsetX, offsetY) newAcc (x + offsetX, y + offsetY) 
    else
        (newAcc, (offsetX, offsetY))

let findAll (term:char list) puzzle (spots:(int*int) list) directionalOffsets =
    directionalOffsets 
    |> List.map(fun offset -> check term puzzle offset [])
    |> List.allPairs(spots)
    |> List.map(fun (spot, lambda) -> (lambda spot, spot))
    |> List.filter(fun ((current, _), _) -> not (current <> term) )
    

let solveFirst (searchTerm:string) input =
    let searchTermArray = searchTerm.ToCharArray() |> List.ofSeq
    let theSpots = scanFor (List.item 0 searchTermArray) input
    findAll (searchTermArray) input theSpots [(1, 1); (1, 0); (1, -1); (0, -1); (-1, -1); (-1, 0); (-1, 1); (0, 1)]    
    |> List.length