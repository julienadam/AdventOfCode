#time "on"
#load "../../Tools.fs"
#load "../../Tools/Directions.fs"
#load "../../Tools/Array2DTools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

open Array2DTools


let getOpenNeighbors (dir, n) = 
    match dir, n with
    | Up, '|' -> true
    | Up, 'F' -> true
    | Up, '7' -> true
    | Down, '|' -> true
    | Down, 'J' -> true
    | Down, 'L' -> true
    | Left, '-' -> true
    | Left, 'F' -> true
    | Left, 'L' -> true
    | Right, '-' -> true
    | Right, '7' -> true
    | Right, 'J' -> true
    | _,'#' -> false
    | _,'.' -> true
    | _ -> false
        // failwith $"Unknown case for dir {dir} and tile {n}"

let tileCost = function
    | '|' -> 2L 
    | '-' -> 3L 
    | 'F' -> 5L 
    | '7' -> 7L 
    | 'L' -> 11L
    | 'J' -> 13L
    | _ -> 0L

let positionedTileCost (r,c,v) = tileCost v * (1L + (r |> int64) + 1000L * (c |> int64))

let gridCost grid = 
    grid
    |> enumArray2d
    |> Seq.map positionedTileCost
    |> Seq.sum

let getInput name = 
    File.ReadAllLines(getInputPath2026 name)
    |> array2D

let repair (grid:char[,]) =
    let setCell neighborList r c =
        match neighborList with 
        | [Up; Down] -> grid[r,c] <- '|'    
        | [Down; Up] -> grid[r,c] <- '|'
        | [Left; Right] -> grid[r,c] <- '-'
        | [Right; Left] -> grid[r,c] <- '-'
        | [Left; Up] -> grid[r,c] <- 'J'
        | [Up; Left] -> grid[r,c] <- 'J'
        | [Left; Down] -> grid[r,c] <- '7'
        | [Down; Left] -> grid[r,c] <- '7'
        | [Right; Down] -> grid[r,c] <- 'F'
        | [Down; Right] -> grid[r,c] <- 'F'
        | [Right; Up] -> grid[r,c] <- 'L'
        | [Up; Right] -> grid[r,c] <- 'L'
        | _ -> failwithf $"unmatched case {neighborList}"

    let rec tryFill () =
        let mutable modified = 0
        grid |> Array2D.iteri (fun r c v -> 
            if v = '.' then
                let openNeighbours = 
                    grid 
                    |> Array2DTools.getAdjacentValuesWithDirs r c
                    |> Seq.filter getOpenNeighbors
                    |> List.ofSeq 
        
                if openNeighbours.Length = 2 then
                    modified <- modified + 1
                    setCell (openNeighbours |> List.map fst) r c
                else 
                    let nonEmptyNeighbors = openNeighbours |> List.filter (fun (_,c) -> not (c = '.'))
                    if nonEmptyNeighbors.Length = 2 then
                        modified <- modified + 1
                        setCell (nonEmptyNeighbors |> List.map fst) r c
                        
        )
        // printfn $"{modified} tiles modified"
        if modified > 0 then
            tryFill()
    
    tryFill ()
    
    // grid |> printGrid 
    grid


let solve1 name =
    let grid = getInput name
    grid |> repair |> gridCost

Check.That(solve1 "Day09_sample1.txt").IsEqualTo(290521L)
Check.That(solve1 "Day09_sample2.txt").IsEqualTo(1853455L)

#time on
solve1 "Day09.txt"

open System.Collections.Generic

// New idea :
// - run part1
// - put all connected tiles in separate lists
//   - select an non empty trace that is not already in the known sets
//   - follow it both ways, get a list of connected tiles
// - Actually find an non empty trace, follow it both ways and store both ends in a list
// - find all pairs of two adjacent empty cells connected to both ends of the same set
//   - distance between exit of start and exit of end point is 1
// - the two points must NOT be connected so one of the exit traces can be deterministically deduced
//   - for each point calculate the possibilities, 
//   - taking into account the fact that they can't be connected to each other
// - if one of the exit traces can be deduced
//   - add the trace to the list and to the grid
//   - if the trace connects to the end of another chain join them
// - loop and hope this solves the problem ?


// This is correct for the sample inputs but very much **NOT** for the full input

let solve2 name = 
    let grid = getInput name |> repair
    let chains = new List<(int*int)*(int * int)>()
    let visited = new HashSet<int*int>()

    let exits tile =
        match tile with
        | '-' -> [|East;  West |]
        | '|' -> [|North; South|]
        | 'L' -> [|North; East |]
        | 'J' -> [|North; West |]
        | 'F' -> [|South; East |]
        | '7' -> [|South; West |]
        | _ -> failwithf $"Invalid tile {tile}"

    let rec follow r c (dir:Direction) =
        visited.Add(r, c) |> ignore
        let nr,nc = dir.Move(r,c)
        match grid[nr,nc] with
        | '.'  -> r,c
        | tile -> 
            let nd = 
                tile 
                |> exits 
                |> Seq.find (fun d -> not(visited.Contains(d.Move(nr, nc))))
            follow nr nc nd

    let makeChain r c =
        let tile = grid[r,c]
        tile 
        |> exits 
        |> Array.map (fun dir -> follow r c dir) 
        |> tupleize2

    grid |> Array2D.iteri (fun r c v ->
        if not(visited.Contains (r,c)) then
            match v with 
            | '#' -> ()
            | '.' -> ()
            | _ -> 
                // printfn $"finding chain containing {r},{c}"
                let chain = makeChain r c
                // printfn $"Found chain {chain}"
                chains.Add chain 
    )

    

    // for start, end' in chains do
    //     printfn $"{start} <-> {end'}"
    // ()

solve2 "Day09_sample1.txt"
