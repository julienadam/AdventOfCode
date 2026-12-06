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

let print g = 
    printfn "Grid state"
    printfn ""
    g |> Array2DTools.printGridCustomStr (fun a -> ((sprintf $"{a}").PadLeft 5).PadRight 6) |> ignore

// let inline print _ = ()

let solve1 name =
    // Get the input as a list of node pairs with both directions ex (a,b) and (b,a)
    let input = 
        getInput name 
        |> Seq.collect parseLine
        
    // The input is a square grid so we can get the size with sqrt on the list of nodes
    let side = Math.Sqrt(input |> Seq.map fst |> Seq.distinct |> Seq.length |> float) |> int
    let groupedByNode = input |> Seq.groupBy fst |> Seq.map (fun (g, items) -> g, items |> Set.ofSeq)

    // Find the corners, they have only two connections
    let mutable corners = groupedByNode |> Seq.filter (fun (g, connections) -> connections |> Set.count = 2) |> Seq.map fst |> Set.ofSeq |> Dump

    // Find the edges, they have 3 connections
    let mutable edges = groupedByNode |> Seq.filter (fun (g, connections) -> connections |> Set.count = 3) |> Seq.map fst |> Set.ofSeq |> Dump

    // Find the center nodes, they have 4 connections
    // let centerNodes = groupedByNode |> Seq.filter (fun (g, connections) -> connections |> Set.count = 4) |> Map.ofSeq

    let findAdjacentEdge here = input |> Seq.find (fun (a,b) -> a = here && edges.Contains b) |> snd
    let findAdjacentCorner here = input |> Seq.find (fun (a,b) -> a = here && corners.Contains b) |> snd

    let mutable placed = Set.empty
    let grid = Array2D.create side side 0
    let c1 = corners |> Seq.head
    printfn $"Top left corner is {c1}"
    // Place one of the corners
    grid[0,0] <- c1
    placed <- placed |> Set.add c1
    corners <- corners |> Set.remove c1
    grid |> print
    let mutable current = c1
    for col = 1 to side - 2 do
        let next = findAdjacentEdge current
        edges <- edges.Remove next
        grid[0, col] <- next
        placed <- placed |> Set.add next
        current <- next
        grid |> print
        
    let c2 = findAdjacentCorner current
    printfn $"Top right corner is {c2}"
    corners <- corners |> Set.remove c2
    grid[0, side - 1] <- c2
    placed <- placed |> Set.add c2
    current <- c2

    for row = 1 to side - 2 do
        let next = findAdjacentEdge current
        edges <- edges.Remove next
        grid[row, side - 1] <- next
        placed <- placed |> Set.add next
        current <- next
        grid |> print

    let c3 = findAdjacentCorner current
    corners <- corners |> Set.remove c3
    grid[side - 1, side - 1] <- c3
    placed <- placed |> Set.add c3
    current <- c3
    grid |> print
    for col = side - 2 downto 1 do
        let next = findAdjacentEdge current
        edges <- edges.Remove next
        grid[side - 1, col] <- next
        placed <- placed |> Set.add next
        current <- next
        grid |> print
    
    let c4 = findAdjacentCorner current
    corners <- corners |> Set.remove c4
    grid[side - 1, 0] <- c4
    placed <- placed |> Set.add c4
    current <- c4
    grid |> print
    
    for row = side - 2 downto 1 do
        let next = findAdjacentEdge current
        edges <- edges.Remove next
        grid[row, 0] <- next
        placed <- placed |> Set.add next
        current <- next
        grid |> print
    
    // let remaining = groupedByNode |> Set.filter (fun (n, items) -> edges |> Set.contains)
    for row = 1 to side - 2 do
        for col = 1 to side - 2 do
            let left = grid[row, col - 1]
            let up = grid[row - 1, col]
            // printfn $"Finding cell right of {left} and down from {up}"
            let leftCands = input |> Seq.filter( fun (a,b) -> a = left) |> Seq.map snd |> Set.ofSeq
            let upCands = input |> Seq.filter( fun (a,b) -> a = up) |> Seq.map snd |> Set.ofSeq
            let result = Set.difference (leftCands |> Set.intersect upCands) placed
            if not(result.Count = 1) then
                failwithf $"{result}, intersection of {leftCands} and {upCands} excluding {placed} should have one single element"
            grid[row, col] <- result |> Seq.head
            placed <- placed |> Set.add grid[row, col]
            grid |> print
    
    grid |> Array2D.iter (fun x -> if x = 0 then failwithf "Should not have a zero at the end of the filling algorithm")

    grid[side / 2, side / 2]

    // let gridSize = input |> 

// Check.That(solve1 "Day06_sample1.txt").IsEqualTo(6)
#time on 
solve1 "Day06.txt"
