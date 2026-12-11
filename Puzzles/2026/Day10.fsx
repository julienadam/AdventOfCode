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
open AStar

let getInput name = 
    File.ReadAllText(getInputPath2026 name)
    |> ssplit "\n\n"
    |> Array.map (fun s -> s |> splitLines |> array2D)

let BOT = '@'
let SHELTER = 'S'
let CRYSTAL = '#'
let EMPTY = '.'
// let moveBotToShelter (grid:char[,]) ((r,c):int*int) =
//     let goal = grid[gr,gc] = SHELTER  
//     FullAStar.search (r,c) isGoal 
//     0

open FullAStar
open Distance

let moveBotsToShelter (grid:char[,]) =
    let rb,cb,_ = grid |> findi (fun _ _ v -> v = BOT)
    let rs,cs,_ = grid |> findi (fun _ _ v -> v = SHELTER)
    
    let getValidMoves (row, col) = 
        grid 
        |> getAdjacent row col
        |> Seq.where (fun (_,_,v) -> v = EMPTY || v  = SHELTER)
        |> Seq.map (fun (row, col, _) -> row, col)

    let config : FullAStar.Config<int * int> = {
        neighbors = getValidMoves
        gCost = fun _ _ -> 1.0
        fCost = fun (r1, c1) (r2, c2) -> manhattanDistance r1 c1 r2 c2
        maxIterations = None
    }

    match FullAStar.search (rb,cb) (rs,cs) config with
    | Some p -> (p |> Seq.length) - 1
    | _ -> failwithf $"No path from {rb},{cb} to {rs},{cs}"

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

Check.That(solve1 "Day10_sample1.txt").IsEqualTo 48384L

#time on
let part1 = solve1 "Day10.txt"
printfn $"{part1}"

let printPositions (pos:(int*int)[]) =
    let sb = new System.Text.StringBuilder()
    sb.Append("[")
    for (r,c) in pos do
        sb.Append(r).Append(",").Append(c).Append(";")
    sb.Append("]")

let moveAllBotsToShelter (grids:char[,] array) =
    let botPositions = 
        grids 
        |> Array.map (fun g -> 
            let r,c,v = g |> findi (fun _ _ v -> v = BOT)
            r,c
        )
    let shelterPositions = 
        grids 
        |> Array.map (fun g -> 
            let r,c,v = g |> findi (fun _ _ v -> v = SHELTER)
            r,c
        )
    // printfn $"{botPositions |> printPositions} to {shelterPositions |> printPositions}"

    let getValidMoves (positions:(int * int)[]) =
        [South; East; North; West]
        |> Seq.choose (fun d ->
            let nextPositions = 
                positions 
                |> Array.mapi (fun i (r,c) -> 
                    let nr,nc = d.Move(r,c)
                    if grids[i][nr,nc] = '#' then 
                        r,c
                    else
                        nr,nc
                )
            if positions = nextPositions then
                None
            else
                Some nextPositions
        )
        
    let config : FullAStar.Config<(int * int)[]> = {
        neighbors = getValidMoves
        gCost = fun _ _ -> 1.0
        fCost = fun (positions1) (positions2) -> 
            Seq.zip positions1 positions2
            |> Seq.sumBy (fun ((r1,c1),(r2,c2)) -> manhattanDistance r1 c1 r2 c2)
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
    |> Seq.fold (fun a b -> (a |> int64) * (b |> int64)) 1L  

Check.That(solve2 "Day10_sample1.txt").IsEqualTo (21L*34L*16L)

// #time on
// solve2 "Day10.txt"