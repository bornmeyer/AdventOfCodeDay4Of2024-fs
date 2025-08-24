module SecondProblemSolver

type Axis = X | Y

let empty = 32 |> char

let cube = 
    array2D[
        ['M'; empty; 'S'];
        [ empty; 'A'; empty];
        ['M'; empty; 'S'];
    ]

let rotate cube = 
    let height, width = Array2D.length1 cube, Array2D.length2 cube
    Array2D.init width height (fun row column -> Array2D.get cube (height - column - 1) row)

[<TailCall>]
let rec rotateTimes cube rotations acc = 
    if (acc |> List.length) < rotations then
        let rotated = cube |> rotate
        rotateTimes rotated rotations (acc @ [rotated])
    else
        acc

let getCubes cube = rotateTimes cube 4 []

let getWindow x y width height (input:char array2d) =
    input.[y.. (y+height-1), x.. (x+width-1)]

let canMove (axis:Axis) oldPos distance (window: char array2d) (input:char array2d) =
    match axis with
    | X -> oldPos + ((Array2D.length2 window) + distance) <= ((Array2D.length2 input))
    | Y -> oldPos + ((window |> Array2D.length1) + distance) <= (input |> Array2D.length1)

let isMatch pattern (win:char array2d) = seq {
    for x in Array2D.base1 pattern .. Array2D.length1 pattern - 1 do
        for y in Array2D.base2 pattern .. Array2D.length2 pattern - 1 do
            yield pattern.[x, y] = empty || pattern.[x, y] = win.[x, y]}

let matches (searchPatterns:char array2d list) (window:char array2d) = 
    searchPatterns 
    |> Seq.map(fun x -> isMatch x window) 
    |> Seq.exists(fun x -> x |> Seq.forall(fun k -> k))    

[<TailCall>]
let rec scan' (searchPattern:char array2d) (startX:int) (startY:int) (step:int) (acc:int) (puzzle:char array2d) = 
    let window = getWindow startX startY (searchPattern |> Array2D.length2) (searchPattern |> Array2D.length1) puzzle
    let newAcc = 
        if (matches (searchPattern |> getCubes) window) then
            acc + 1
        else
            acc
    let next = 
        match (canMove Axis.X startX step window puzzle), (canMove Axis.Y startY step window puzzle) with
        | true, _ -> scan' searchPattern (startX + step) startY step newAcc
        | false, true -> scan' searchPattern 0 (startY + step) step newAcc
        | _ -> fun _ -> newAcc

    next(puzzle)

let solve puzzle =
    scan' cube 0 0 1 0 puzzle