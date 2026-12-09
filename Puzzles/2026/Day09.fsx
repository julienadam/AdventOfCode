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

let gridCost grid = 
    grid
    |> enumArray2d
    |> Seq.map (fun (r,c,v) -> tileCost v * (1L + (r |> int64) + 1000L * (c |> int64)))
    |> Seq.sum

let getInput name = 
    File.ReadAllLines(getInputPath2026 name)
    |> array2D

let solve1 input =
    let grid = getInput input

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
    
    grid |> printGrid 
    grid |> gridCost


Check.That(solve1 "Day09_sample1.txt").IsEqualTo(290521L)
Check.That(solve1 "Day09_sample2.txt").IsEqualTo(1853455L)

#time on
solve1 "Day09.txt"

let solve2 input =
    let grid = getInput input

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

    let rec tryFill g =
        let grid = g |> Array2D.copy
        printfn "Filling"
        let mutable modified = 0
        grid |> Array2D.iteri (fun r c v -> 
            if v = '.' then
                let openNeighbours = 
                    grid 
                    |> Array2DTools.getAdjacentValuesWithDirs r c
                    |> Seq.filter getOpenNeighbors
                    |> List.ofSeq 
        
                if openNeighbours.Length = 1 then
                    // invalid cell, this path is wrong
                    
                else  if openNeighbours.Length = 2 then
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
            tryFill grid
    
    tryFill ()
    
    grid |> printGrid 
    grid |> gridCost
