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
solve1 "Day10.txt"