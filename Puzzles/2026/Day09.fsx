#time "on"
#load "../../Tools.fs"
#load "../../Tools/Directions.fs"
#load "../../Tools/Array2DTools.fs"
#load "../../Tools/Distance.fs"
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

let inline place r c t (grid:'a[,]) =
    // if r = 87 && c = 73 then
    //     printfn $"Placing {t} at {r},{c}"
    // if r = 87 && c = 74 then
    //     printfn $"Placing {t} at {r},{c}"
    grid[r,c] <- t

let repair (grid:char[,]) =
    let setCell neighborList r c =
        match neighborList with 
        | [Up; Down]    -> grid |> place r c '|'    
        | [Down; Up]    -> grid |> place r c '|'
        | [Left; Right] -> grid |> place r c '-'
        | [Right; Left] -> grid |> place r c '-'
        | [Left; Up]    -> grid |> place r c 'J'
        | [Up; Left]    -> grid |> place r c 'J'
        | [Left; Down]  -> grid |> place r c '7'
        | [Down; Left]  -> grid |> place r c '7'
        | [Right; Down] -> grid |> place r c 'F'
        | [Down; Right] -> grid |> place r c 'F'
        | [Right; Up]   -> grid |> place r c 'L'
        | [Up; Right]   -> grid |> place r c 'L'
        | _ -> failwithf $"unmatched case {neighborList}"

    let rec tryFill () =
        let mutable modified = 0
        grid |> Array2D.iteri (fun r c v -> 
            if v = '.' then
                let openNeighbours = 
                    grid 
                    |> getAdjacentValuesWithDirs r c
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

Check.That(solve1 "Day09_sample1.txt").IsEqualTo 290521L
Check.That(solve1 "Day09_sample2.txt").IsEqualTo 1853455L

#time on
solve1 "Day09.txt"

open System.Collections.Generic

// New idea :
// - run part1
// - put all connected tiles in separate lists
//   - select an non empty trace that is not already in the known sets
//   - follow it both ways, get a list of connected tiles
// - Better yet, find an non empty trace, follow it both ways and store both ends in a list
// - find all pairs of two adjacent empty cells connected to both ends of the same set
//   - distance between exit of start and exit of end point is 1
// - the two points must NOT be connected so one of the exit traces can be deterministically deduced
//   - for each point calculate the possibilities, 
//   - taking into account the fact that they can't be connected to each other
// - if one of the exit traces can be deduced
//   - add the trace to the list and to the grid
//   - if the trace connects to the end of another chain join them
// - loop and hope this solves the problem ?

let solve2 name = 
    let grid = getInput name |> repair
    // grid |> printGrid  
    let rec solve () =
        if grid |> exists (fun (r,c,v) -> v = '.') |> not then
            printfn "Grid solved"
        else
            let chains = new List<(int*int)*(int * int)>()
            let visited = new HashSet<int*int>()

            // List of open directions by tile
            let exits tile =
                match tile with
                | '-' -> [|East;  West |]
                | '|' -> [|North; South|]
                | 'L' -> [|North; East |]
                | 'J' -> [|North; West |]
                | 'F' -> [|South; East |]
                | '7' -> [|South; West |]
                | _ -> failwithf $"Invalid tile {tile}"

            // from a tile and a direction, follow the chain until it reaches an empty cell and 
            // return the last link of the chain
            let rec follow r c (dir:Direction) =
                visited.Add(r, c) |> ignore
                let nr,nc = dir.Move(r,c)
                match grid[nr,nc] with
                | '.'  -> r,c
                | tile -> 
                    let nd = 
                        tile 
                        |> exits 
                        |> Seq.tryFind (fun d -> not(visited.Contains(d.Move(nr, nc))))
                    match nd with
                    | Some nd -> follow nr nc nd
                    | None -> failwithf $"Invalid chain, {nr},{nc} is a dead end"

            // Take a tile, find both ends of the chain it belongs to
            let makeChain r c =
                let tile = grid[r,c]
                tile 
                |> exits 
                |> Array.map (fun dir -> follow r c dir) 
                |> tupleize2

            // Scan the whole grid and find all the chains
            grid |> Array2D.iteri (fun r c v ->
                if not(visited.Contains (r,c)) then
                    match v with 
                    | '#' -> ()
                    | '.' -> ()
                    | _ -> chains.Add (makeChain r c) 
            )
        
            // find all open directions of a tile except the 2 given ones
            let validDirectionsExcepting (r,c) forbiddenPos1 forbiddenPos2 =
                [North;South;East;West] |> List.filter (fun d ->
                    let nr,nc = d.Move(r,c)
                    if not(grid |> isInBounds nr nc) || grid[nr,nc] = '#' || (nr,nc) = forbiddenPos1 || (nr,nc) = forbiddenPos2 then
                        false
                    else
                        match d,grid[nr,nc] with
                        | _,'.' -> true
                        | South, 'L' -> true
                        | South, 'J' -> true
                        | North, '7' -> true
                        | North, 'F' -> true
                        | East, '7' -> true
                        | East, 'J' -> true
                        | West, 'L' -> true
                        | West, 'F' -> true
                        | West, '-' -> true
                        | East, '-' -> true
                        | North, '|' -> true
                        | South, '|' -> true
                        | _ ->
                            false
                )

            // deduce the tile given a tuple of directions
            let dirsToTile = function
                | South, South -> '|'
                | North, North -> '|'
                | East, East -> '-'
                | West, West -> '-'
                | North, East -> 'F'
                | North, West -> '7'
                | South, East -> 'L'
                | South, West -> 'J'
                | East, North -> 'J'
                | East, South -> '7'
                | West, North -> 'L'
                | West, South -> 'F'
                | _ -> failwithf "invalid combination of moves"

            // Loop on all the current chains
            for (r1,c1),(r2,c2) in chains do
                // Find the exits of both ends
                let d1,(er1,ec1) = grid[r1,c1] |> exits |> Seq.pick (fun d -> 
                    let pr,pc = d.Move(r1,c1)
                    if grid[pr,pc] = '.' then Some (d,(pr,pc)) else None)
                let d2,(er2,ec2) = grid[r2,c2] |> exits |> Seq.pick (fun d -> 
                    let pr,pc = d.Move(r2,c2)
                    if grid[pr,pc] = '.' then Some (d,(pr,pc)) else None)
                // If the exists are adjacent (i.e. distance = 1)
                let d = manhattanDistance er1 ec1 er2 ec2
                if d = 1 then
                    // We are not allowed to link both ends as it would cause a loop in the chain
                    // with that in mind, look at the exit tiles and find out if it has only one possible exit
                    // if it is the case, we can place this tile
                    let vd1 = validDirectionsExcepting (er1,ec1) (er2,ec2) (r1,c1)
                    match vd1 with
                    | [singleOpenDir] -> grid |> place er1 ec1 (dirsToTile (d1,singleOpenDir))
                    | [] -> ()
                    | _ -> ()

                    let vd2 = validDirectionsExcepting (er2,ec2) (er1,ec1) (r2,c2)
                    match vd2 with
                    | [singleOpenDir] -> 
                        grid |> place er2 ec2 (dirsToTile (d2,singleOpenDir))
                    | [] -> ()
                    | _ -> ()
            // We have fixed all the tiles that could be determined with the chains
            // repair the grid using part1 now that more tiles have been placed
            grid |> repair |> ignore
            
            // rinse and repeat until the whole grid is solved
            solve ()

    solve ()
    grid |> gridCost
    
Check.That(solve2 "Day09_sample1.txt").IsEqualTo 662985L
Check.That(solve2 "Day09_sample2.txt").IsEqualTo 2663193L

#time on
solve2 "Day09.txt"
