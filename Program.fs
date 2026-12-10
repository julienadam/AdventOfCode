open System
open System.IO
open AdventOfCode
open System.Collections.Generic
open FSharp.Collections.ParallelSeq
open Checked
open BenchmarkDotNet.Running
open BenchmarkDotNet.Attributes

// #time "on"
// #load "../../Tools.fs"
// #load "../../Tools/Directions.fs"
// #load "../../Tools/Array2DTools.fs"
// #r "nuget: NFluent"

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

let gridCost grid = 
    grid
    |> enumArray2d
    |> Seq.map (fun (r,c,v) -> tileCost v * (1L + (r |> int64) + 1000L * (c |> int64)))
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
        printfn "Filling"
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

// Check.That(solve1 "Day09_sample1.txt").IsEqualTo(290521L)
// Check.That(solve1 "Day09_sample2.txt").IsEqualTo(1853455L)

// #time on
// solve1 "Day09.txt"

// Ideas :
// 1 - reuse part 1, try to guess pieces and recurse from a guess until a solution is found or an impossibility is reached
// 2 - try to form a path that loops and has a length of num undamaged cells by walking the grid from a known tile
//     and backtracking when reaching a dead end.
//     Optionally, do it from the result of part 1

let solve2 name =
    // Start from the repaired grid
    let grid = getInput name |> repair
    grid |> printGrid

    // let (startR,startC,_) = 
    //     grid 
    //     |> findi (fun r c v -> match v with | '#' -> false | '.' -> false | _ -> true)

    // Size of the target path    
    let targetSize = grid |> Array2DTools.countWhere(fun r c v -> match v with | '#' -> false | _ -> true)

    let rec walk steps (r,c) (dir:Direction) (path:Map<int*int,int*char>) =
        // if steps > 32 then
        //     printfn "final grid"
        //     let g = Array2D.init (grid |> lenR) (grid |> lenC) (fun r c ->
        //         if path.ContainsKey (r,c) then 
        //             path[r,c] |> snd 
        //         else if grid[r,c] = '#' then 
        //             '#'
        //         else 
        //             '?'
        //     )
        //     g |> printGrid
        // printfn $"on cell at {r},{c} going {dir}"
        // if steps = 2 then
        //     printfn $"Path size {path.Count}"
        //     path 
        //     |> Seq.sortBy (fun kvp -> kvp.Value |> fst)
        //     |> Seq.iter (fun kvp -> printfn $"Step {kvp.Value |> fst} recorded {kvp.Value |> snd} at {kvp.Key}")
        //     None
        // else
        //     let g = Array2D.init (grid |> lenR) (grid |> lenC) (fun r c ->
        //         if path.ContainsKey (r,c) then path[r,c] |> snd else '?'
        //     )
        //     g |> printGrid
        if r = 0 && c = 0 && steps = targetSize then
            Some path
        else
            // r,c is where I am
            // dir is the direction I'm going
            // we start at 0,0 going south

            // compute the new location
            // if theres a compatible circuit at r,c
            //  mark the cell (r,c) as seen, compute the new location and direction and recurse
            // e.g. I'm on 0,0 going South, there's a L at 1,0 -> mark 0,0 as seen, recurse at 1,0 East  
            // if there is nothing '.'
            //   mark the cell (r,c) as seen, compute all 3 possible new directions and recurse

            let nr,nc = dir.Move (r,c)
            if nr < 0 || nr > (grid |> maxR) || nc < 0 || nc > (grid |> maxC) then
                None 
            else if path.ContainsKey (nr,nc) && not (nr = 0 && nc = 0) then 
                // cannot cross any existing path, except for the last tile that completes the loop
                None
            else
                let nv = grid[nr,nc]
                // printfn $"testing cell at {nr},{nc} having {nv} going {dir}"
                match nv,dir with
                | '#', _ -> None
                | '|', South -> walk (steps+1) (nr,nc)  South (path.Add((nr,nc), (steps, nv)))
                | 'L', South -> walk (steps+1) (nr,nc)  East  (path.Add((nr,nc), (steps, nv)))
                | 'J', South -> walk (steps+1) (nr,nc)  West  (path.Add((nr,nc), (steps, nv)))
                | '|', North -> walk (steps+1) (nr, nc) North (path.Add((nr,nc), (steps, nv)))
                | 'F', North -> walk (steps+1) (nr, nc) East  (path.Add((nr,nc), (steps, nv)))
                | '7', North -> walk (steps+1) (nr, nc) West  (path.Add((nr,nc), (steps, nv)))
                | '-', West ->  walk (steps+1) (nr, nc) West  (path.Add((nr,nc), (steps, nv)))
                | 'F', West ->  walk (steps+1) (nr, nc) South (path.Add((nr,nc), (steps, nv)))
                | 'L', West ->  walk (steps+1) (nr, nc) North (path.Add((nr,nc), (steps, nv)))
                | '-', East ->  walk (steps+1) (nr, nc) East  (path.Add((nr,nc), (steps, nv)))
                | 'J', East ->  walk (steps+1) (nr, nc) North (path.Add((nr,nc), (steps, nv)))
                | '7', East ->  walk (steps+1) (nr, nc) South (path.Add((nr,nc), (steps, nv)))
                | '.', South -> 
                    seq {
                        yield walk (steps+1) (nr, nc) South (path.Add((nr,nc), (steps, '|')))
                        yield walk (steps+1) (nr, nc) East  (path.Add((nr,nc), (steps, 'L')))
                        yield walk (steps+1) (nr, nc) West  (path.Add((nr,nc), (steps, 'J')))
                    } |> Seq.tryPick id
                    // [South;East;West] |> List.tryPick (fun d -> walk (nr, nc) d (path.Add((r, c), grid[r, c])))
                | '.', North -> 
                    seq {
                        yield walk (steps+1) (nr, nc) North (path.Add((nr,nc), (steps, '|')))
                        yield walk (steps+1) (nr, nc) East  (path.Add((nr,nc), (steps, 'F')))
                        yield walk (steps+1) (nr, nc) West  (path.Add((nr,nc), (steps, '7')))
                    }
                    |> Seq.tryPick id
                    //[North;East;West] |> List.tryPick (fun d -> walk (nr, nc) d (path.Add((r, c), grid[r, c])))
                | '.', East -> 
                    seq {
                        yield walk (steps+1) (nr, nc) East  (path.Add((nr,nc), (steps, '-')))
                        yield walk (steps+1) (nr, nc) North (path.Add((nr,nc), (steps, 'J')))
                        yield walk (steps+1) (nr, nc) South (path.Add((nr,nc), (steps, '7')))
                    }
                    |> Seq.tryPick id
                    // [East;North;South] |> List.tryPick (fun d -> walk (nr, nc) d (path.Add((r, c), grid[r, c])))
                | '.', West -> 
                    seq {
                        yield walk (steps+1) (nr, nc) West  (path.Add((nr,nc), (steps, '-')))
                        yield walk (steps+1) (nr, nc) North (path.Add((nr,nc), (steps, 'L')))
                        yield walk (steps+1) (nr, nc) South (path.Add((nr,nc), (steps, 'F')))
                    }
                    |> Seq.tryPick id
                    // [West;North;South] |> List.tryPick (fun d -> walk (nr, nc) d (path.Add((r, c), grid[r, c])))
                | _ -> None
            
    // 0,0 if always F, so we start the path going south
    let startPath = Map.empty.Add((0,0),(0,'F'))
    let path = walk 0 (0,0) South startPath
    match path with
    | Some path ->  
        path |> Seq.iter(fun kvp -> 
            let r,c = kvp.Key
            grid[r,c] <- kvp.Value |> snd)
        grid |> gridCost
    | None -> 
        failwithf $"No path found"

solve2 "Day09_sample1.txt"

// [<ShortRunJob>]
// [<MemoryDiagnoser>]
// type public Bench () =
//     let patterns, designs = getInput "Day19.txt"

//     [<Benchmark>]
//     member public this.SolveWithString() = solveCoreString patterns designs

//     [<Benchmark>]
//     member public this.SolveWithMemory() = solveCore patterns designs

//     [<Benchmark>]
//     member public this.SolveWithMemoryParallel() = solveCoreParallel patterns designs

// BenchmarkRunner.Run<Bench>() |> ignore