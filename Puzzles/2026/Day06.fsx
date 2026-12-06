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

#if DEBUG
let print g = 
    printfn "Grid state"
    printfn ""
    g |> Array2DTools.printGridCustomStr (fun a -> ((sprintf $"{a}").PadLeft 5).PadRight 6) |> ignore
#else
let inline print _ = ()
#endif

open System.Collections.Generic

let fillGrid name : int[,]=
        // Get the input as a list of node pairs with both directions ex (a,b) and (b,a)
    let input = 
        getInput name 
        |> Seq.collect parseLine
    let sw = System.Diagnostics.Stopwatch.StartNew()
    // The input is a square grid so we can get the size with sqrt on the list of nodes
    let side = Math.Sqrt(input |> Seq.map fst |> Seq.distinct |> Seq.length |> float) |> int
    let groupedByNode = input |> Seq.groupBy fst |> Seq.map (fun (g, items) -> g, items |> Seq.map snd |> Set.ofSeq)

    // Find the corners, they have only two connections
    let mutable corners = groupedByNode |> Seq.filter (fun (g, connections) -> connections |> Set.count = 2) |> Seq.map fst |> Set.ofSeq

    // Find the edges, they have 3 connections
    let edges = new HashSet<int>(groupedByNode |> Seq.filter (fun (g, connections) -> connections |> Set.count = 3) |> Seq.map fst)

    // Find the center nodes, they have 4 connections
    let centerNodes = new Dictionary<int, Set<int>>(groupedByNode |> Seq.filter (fun (g, connections) -> connections |> Set.count = 4) |> dict)
    printfn $"Preparation phase {sw.Elapsed}"
    sw.Restart()

    // if not(centerNodes.Count + corners.Count + edges.Count = side * side) then
    //     failwith $"Invalid number of filtered nodes"

    let findAdjacentEdge here = input |> Seq.find (fun (a,b) -> a = here && edges.Contains b) |> snd
    let findAdjacentCorner here = input |> Seq.find (fun (a,b) -> a = here && corners.Contains b) |> snd

    let grid = Array2D.create side side 0
    let topLeftCorner = corners |> Seq.head
    grid[0,0] <- topLeftCorner
    corners <- corners |> Set.remove topLeftCorner
    grid |> print
    let mutable current = topLeftCorner
    for col = 1 to side - 2 do
        let next = findAdjacentEdge current
        edges.Remove next |> ignore
        grid[0, col] <- next
        current <- next
        grid |> print
        
    let topRightCorner = findAdjacentCorner current
    corners <- corners |> Set.remove topRightCorner
    grid[0, side - 1] <- topRightCorner
    current <- topRightCorner

    for row = 1 to side - 2 do
        let next = findAdjacentEdge current
        edges.Remove next |> ignore
        grid[row, side - 1] <- next
        current <- next
        grid |> print

    let bottomRight = findAdjacentCorner current
    corners <- corners |> Set.remove bottomRight
    grid[side - 1, side - 1] <- bottomRight
    current <- bottomRight
    grid |> print
    for col = side - 2 downto 1 do
        let next = findAdjacentEdge current
        edges.Remove next |> ignore
        grid[side - 1, col] <- next
        current <- next
        grid |> print
    
    let bottomLeft = findAdjacentCorner current
    corners <- corners |> Set.remove bottomLeft
    grid[side - 1, 0] <- bottomLeft
    current <- bottomLeft
    grid |> print
    printfn $"Sides phase {sw.Elapsed}"
    sw.Restart()

    for row = side - 2 downto 1 do
        let next = findAdjacentEdge current
        edges.Remove next |> ignore
        grid[row, 0] <- next
        current <- next
        grid |> print
    
    for row = 1 to side - 2 do
        for col = 1 to side - 2 do
            let left = grid[row, col - 1]
            let up = grid[row - 1, col]
            let result = centerNodes |> Seq.filter (fun kvp -> kvp.Value.Contains left && kvp.Value.Contains up) |> Seq.exactlyOne
            grid[row, col] <- result.Key
            centerNodes.Remove result.Key |> ignore
            grid |> print

    printfn $"Center phase {sw.Elapsed}"
    sw.Restart()

#if DEBUG    
    grid |> Array2D.iter (fun x -> if x = 0 then failwithf "Should not have a zero at the end of the filling algorithm")
#endif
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