//FirstProblemSolver.solveFirst "XMAS" "large_puzzle.txt" |> printfn "%A"
//FirstProblemSolver.solveSecond "MAS" "small_puzzle.txt" |> printfn "%A"

let puzzle = Shared.prepareInput "large_puzzle.txt"
puzzle |> FirstProblemSolver.solveFirst "XMAS" |> printfn "%A"
(puzzle |> array2D) |> SecondProblemSolver.solve |> printfn "%A"