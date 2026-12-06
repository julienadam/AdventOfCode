#time "on"
#load "../../Tools.fs"
#load "../../Tools/Array2DTools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllLines(getInputPath2026 name)

let parseLine (l:string) = 
    let from, to' = l.Split("-") |> tupleize2
    let f = from |> int
    to' |> splitIntList |> Seq.collect (fun t -> [f, t; t, f]) |> Set.ofSeq

// let print g = 
//     printfn "Grid state"
//     printfn ""
//     g |> Array2DTools.printGridCustomStr (fun a -> ((sprintf $"{a}").PadLeft 5).PadRight 6) |> ignore

open System.Collections.Generic

let fillGrid name : int[,]=
    // Get the input as a list of node pairs with both directions ex (a,b) and (b,a)
    let input = 
        getInput name 
        |> Seq.collect parseLine
    // The input is a square grid so we can get the size with sqrt on the list of nodes
    let side = Math.Sqrt(input |> Seq.map fst |> Seq.distinct |> Seq.length |> float) |> int
    let groupedByNode = new Dictionary<int, Set<int>>(input |> Seq.groupBy fst |> Seq.map (fun (g, items) -> g, items |> Seq.map snd |> Set.ofSeq) |> dict)

    let grid = Array2D.create side side 0
    // Fill from 0,0 using the first corner in the input
    // filling every column left to right of every row to to bottom
    for r = 0 to side - 1 do
        for c= 0 to side - 1 do
            let result = 
                match r,c with
                // Top left corner
                | 0, 0 ->                                   groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 2) |> Seq.head // Take the first corner we can find
                // Top right corner
                | 0, x when x = side - 1 ->                 groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 2 && kvp.Value |> Set.contains grid[r, c-1]) |> Seq.head
                // Bottom left corner
                | x, 0 when x = side - 1 ->                 groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 2 && kvp.Value |> Set.contains grid[r-1, c]) |> Seq.head
                // Bottom right corner
                | x, y when x = side - 1 && y = side - 1 -> groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 2 && kvp.Value |> Set.contains grid[r, c-1]) |> Seq.head
                // Top edge
                | 0, x when x < side - 1 ->                 groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 3 && kvp.Value |> Set.contains grid[r, c-1]) |> Seq.head
                // Bottom edge
                | x, _ when x = side - 1 ->                 groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 3 && kvp.Value |> Set.contains grid[r, c-1]) |> Seq.head
                // Left edge
                | _, 0 ->                                   groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 3 && kvp.Value |> Set.contains grid[r-1, c]) |> Seq.head
                // Right edge
                | _, x when x = side - 1 ->                 groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 3 && kvp.Value |> Set.contains grid[r, c-1] && kvp.Value |> Set.contains grid[r-1, c]) |> Seq.head
                // Center
                | _,_ ->                                    groupedByNode |> Seq.filter (fun kvp -> kvp.Value |> Set.count = 4 && kvp.Value |> Set.contains grid[r, c-1] && kvp.Value |> Set.contains grid[r-1, c]) |> Seq.head
            grid[r,c] <- result.Key          
            groupedByNode.Remove result.Key |> ignore
    grid

let solve1 name =
    let grid:int[,] = fillGrid name
    let side = grid |> Array2D.length1
    grid, grid[side / 2, side / 2]

Check.That(solve1 "Day06_sample1.txt" |> snd).IsEqualTo(6)

#time on 
let gridFromPart1, solutionPart1 = solve1 "Day06.txt"
printfn $"Part 1 : {solutionPart1}"

let solve2 () =
    let mutable grid:int[,] = gridFromPart1
    // yield every rotation and mirrored version of the grid
    let grids = seq {
        for _ = 1 to 3 do
            yield grid
            grid <- grid |> Array2DTools.flipV
            yield grid
            grid <- grid |> Array2DTools.rotate
    }

    let r2026, c2026 = 
        grids 
        |> Seq.pick (fun g -> 
            let r1,c1,_  = g |> Array2DTools.findi (fun _ _ v -> v = 1)
            let r2,c2,_  = g |> Array2DTools.findi (fun _ _ v -> v = 2)
            let r3,c3,_  = g |> Array2DTools.findi (fun _ _ v -> v = 3)
            // The grid is rotated, flipped and also not at 0,0 so we need to check the positions of 
            // lights 2 and 3 relative to the position of light 1
            let offsetR = 47-r1
            let offsetC = 30-c1
            if r2+offsetR = 29 && r3+offsetR = 56 && c2+offsetC = 59 && c3+offsetC = 35 then
                let r,c,_ = g |> Array2DTools.findi (fun _ _ v -> v = 2026)
                // translate so that the result is in the solution's coordinate system
                (r + offsetR, c + offsetC) |> Some
            else
                None
        )
            
    printfn $"{r2026},{c2026}"

#time on 
solve2 ()