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
let getInput name = 
    let grid =
        File.ReadAllLines(getInputPath2026 name)
        |> array2D
        // |> printGrid

    let tryFill changes =
        let mutable openWith3OrMore = [] 
        grid |> Array2D.iteri (fun r c v -> 
            if v = '.' then
                let openNeighbours = 
                    grid 
                    |> Array2DTools.getAdjacentValuesWithDirs r c
                    |> Seq.filter (fun (dir, n) -> 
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
                        | _ -> failwith $"Unknown case for dir {dir} and tile {n}"
                    )
                    |> Seq.map fst
                    |> List.ofSeq
                if openNeighbours.Length = 2 then
                    match openNeighbours with
                    | [Up; Down] -> grid[r,c] <- '|'
                    | [Down; Up] -> grid[r,c] <- '|'
                    // etc
                else if openNeighbours.Length = 1 then
                    // ??
                else if openNeighbours.Length >= 3 then
                    // add to list of candidates, select one, fill it and recurse, marking the choices so they can be removed afterwards
                    
        )

        // match found with
        // | Some opentile ->
        //     match opentile with
        //     | [Up;Down] -> grid[r,c] <- '|'
        // | None ->
        //     grid
    
    tryFill grid

let solve1 input =
    getInput input |> Dump

solve1 "Day09_sample1.txt"
