#time "on"
#load "../../Tools.fs"
#load "../../Tools/Directions.fs"
#load "../../Tools/Distance.fs"
#load "../../Tools/Array2DTools.fs"
#load "../../Tools/AStar.fs"
#r "nuget: NFluent"


open System
open System.IO
open AdventOfCode
open Checked
open NFluent
open Array2DTools

let getInput name = 
    File.ReadAllText(getInputPath2026 name)
    |> ssplit "\n\n"
    |> Array.map (fun s -> s |> splitLines |> array2D)

let BOT = '@'
let SHELTER = 'S'
let CRYSTAL = '#'
let EMPTY = '.'

let stepsToShelter (startR, startC) (goalR, goalC) (grid: char[,]) =
    if startR = goalR && startC = goalC then
        0    
    else
        let getValidMoves (row, col) =
            grid
            |> getAdjacent row col
            |> Seq.where (fun (_, _, v) -> not (v = CRYSTAL))
            |> Seq.map (fun (row, col, _) -> row, col)

        let config: FullAStar.Config<int * int> =
            {
                neighbors = getValidMoves
                gCost = fun _ _ -> 1.0
                fCost = fun (r1, c1) (r2, c2) -> manhattanDistance r1 c1 r2 c2
                maxIterations = None
            }

        match FullAStar.search (startR, startC) (goalR, goalC) config with
        | Some p -> (p |> Seq.length) - 1
        | _ -> failwithf $"No path from {(startR, startC)} to {(goalR, goalC)}"

let moveBotsToShelter (grid:char[,]) =
    let rb,cb,_ = grid |> findi (fun _ _ v -> v = BOT)
    let rs, cs, _ = grid |> findi (fun _ _ v -> v = SHELTER)
    stepsToShelter (rb,cb) (rs,cs) grid
    
let splitGrid grid = seq {
    yield 0
    for c = 2 to (grid |> maxC) - 2 do
        if grid[*,c] |> Seq.forall (fun v -> v = CRYSTAL) then
            yield c
    yield grid |> maxC
}
let solve1 name =
    let grids = getInput name
    grids 
    |> Seq.map (fun g -> 
        g 
        |> splitGrid 
        |> Seq.pairwise 
        |> Seq.map (fun (c1,c2) -> g[0..g|> maxR,c1..c2])
        |> Seq.map moveBotsToShelter
        |> Seq.sum
    )
    |> Seq.fold (fun a b -> (a |> int64) * (b |> int64)) 1L  

// Check.That(solve1 "Day10_sample1.txt").IsEqualTo 48384L

// #time on
// let part1 = solve1 "Day10.txt"
// printfn $"{part1}"

let printPositions (pos:(int*int)list) =
    let sb = new System.Text.StringBuilder()
    sb.Append("[") |> ignore
    for (r,c) in pos do
        sb.Append(r).Append(",").Append(c).Append(";") |> ignore
    sb.Append("]")

let moveAllBotsToShelter (grids:char[,] array) =
    let botPositions = 
        grids 
        |> Array.map (fun g -> 
            let r,c,_ = g |> findi (fun _ _ v -> v = BOT)
            r,c
        ) |> Array.toList
    let shelterPositions = 
        grids 
        |> Array.map (fun g -> 
            let r,c,_ = g |> findi (fun _ _ v -> v = SHELTER)
            r,c
        ) |> Array.toList
    // printfn $"{botPositions |> printPositions} to {shelterPositions |> printPositions}"

    let getValidMoves (positions:(int * int)list) =
        [South; East; North; West]
        |> Seq.choose (fun d ->
            let nextPositions = 
                positions 
                |> List.mapi (fun i (r,c) -> 
                    let nr,nc = d.Move(r,c)
                    if grids[i][nr,nc] = '#' then 
                        r,c // can't move
                    else
                        nr,nc // legal move
                )
            if positions = nextPositions then
                // printfn $"{positions |> printPositions} same as {nextPositions |> printPositions}"
                None // Nothing moved
            else
                // printfn $"moves found at {nextPositions |> printPositions}"
                Some nextPositions
        )
        
    // Stores the distance to shelter for every step we already encountered
    let memoSteps = System.Collections.Generic.Dictionary<(int*((int*int)*(int*int))), int>()
    // OPTIMIZATION: store all points in the best path instead of just the start point

    let config : FullAStar.Config<(int * int) list> = {
        neighbors = getValidMoves
        gCost = fun _ _ -> 1.0
        fCost = fun (positions1) (positions2) ->
            // heuristic : longest distance of any bot to its shelter
            let distances = 
                Seq.zip positions1 positions2
                |> Seq.indexed
                |> Seq.map (fun (i,((r1,c1),(r2,c2))) -> 
                    match memoSteps.TryGetValue((i,((r1,c1),(r2,c2)))) with
                    | true, d -> d
                    | false, _ ->
                        let d = stepsToShelter (r1,c1) (r2,c2) grids[i]
                        memoSteps.Add((i,((r1,c1),(r2,c2))), d)
                        d)
            distances |> Seq.max |> float
        maxIterations = None
    }

    match FullAStar.search botPositions shelterPositions config with
    | Some p -> 
        (p |> Seq.length) - 1
    | _ -> 
        failwithf $"No path found"

let solve2 name =
    let grids = getInput name
    grids 
    |> Array.map (fun g -> 
        g 
        |> splitGrid 
        |> Seq.pairwise 
        |> Seq.map (fun (c1,c2) -> g[0..g|> maxR,c1..c2])
        |> Seq.toArray
    )
    |> Seq.map moveAllBotsToShelter
    |> Seq.toArray |> Dump
    |> Seq.fold (fun a b -> (a |> int64) * (b |> int64)) 1L  

// There's a bug in the reconstruct function of the A* algo
// for some reason a loop forms in the path map
// 

#time on
Check.That(solve2 "Day10_sample1.txt").IsEqualTo (21L*34L*16L)

#time on
solve2 "Day10.txt"

// 730422000 <- correct
// 749935725 <-too high

// 730422000. / 33. /25. / 31. /70.

// 33L  // correct
// 25L  // correct
// 31L  // incorrect
// 71L  // should be 70
// 413L // should be 408
