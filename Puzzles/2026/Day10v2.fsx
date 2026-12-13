#load "../../Tools.fs"
#load "../../Tools/Directions.fs"
#load "../../Tools/Distance.fs"
#load "../../Tools/Array2DTools.fs"
#r "nuget: NFluent"

open System.Collections.Generic
open System
open System.IO
open AdventOfCode.Array2DTools
open AdventOfCode.Directions
open AdventOfCode
open NFluent

let BOT = '@'
let SHELTER = 'S'
let CRYSTAL = '#'

let getInput name = 
    File.ReadAllText(getInputPath2026 name)
    |> ssplit "\n\n"
    |> Array.map (fun s -> s |> splitLines |> array2D)

let findAll target (map: char[,]) =
    [
        for r in 0 .. (map |> maxR) do
            for c in 0 .. (map |> maxC) do
                if map[r,c] = target then
                    r,c
    ]

let distancesToShelters (grid: char[,]) shelters =
    let dist = Array2D.create (grid |> lenR) (grid |> lenC) Int32.MaxValue
    let q = Queue<int * int>()

    for r,c in shelters do
        dist[r,c] <- 0
        q.Enqueue(r,c)

    while q.Count > 0 do
        let r,c = q.Dequeue()
        let nextDist = dist[r,c] + 1

        for dir in Direction.All do
            let nr, nc = dir.Move (r,c)

            if grid[nr, nc] <> CRYSTAL && nextDist < dist[nr, nc] then
                dist[nr, nc] <- nextDist
                q.Enqueue(nr, nc)
    dist

let solve (grid: char[,]) =
    let bots = findAll BOT grid
    let shelters = findAll SHELTER grid
    let distances = distancesToShelters grid shelters
    bots |> List.sumBy (fun (r,c) -> int64 distances[r,c])

let solve1 name = 
    let grids = getInput name
    grids |> Array.map solve |> Array.reduce (*)

Check.That(solve1 "Day10_sample1.txt").IsEqualTo 48384L

#time on
solve1 "Day10.txt"

let solveSync (grid: char[,]) =
    let bots = findAll BOT grid
    let shelters = findAll SHELTER grid
    let distances = distancesToShelters grid shelters

    let heuristic state =
        state |> List.map (fun (r,c) -> distances[r,c]) |> List.max

    let moveBots state (dir:Direction) =
        state
        |> List.map (fun (r,c) ->
            let nr,nc = dir.Move (r,c)
            if grid[nr,nc] = CRYSTAL then r,c else nr,nc)

    let gScore = Dictionary<(int * int) list, int>()
    let pq = PriorityQueue<(int * int) list, int * int>()
    gScore[bots] <- 0
    pq.Enqueue(bots, (heuristic bots, heuristic bots))

    let rec aStar () =
        match pq.TryDequeue() with
        | false, _, _ -> failwith "Not found"
        | true, curr, _ when curr = shelters -> int64 gScore[curr]
        | true, curr, (f, h) when f - h > gScore[curr] -> aStar ()
        | true, curr, _ ->
            let ng = gScore[curr] + 1

            for dir in Direction.All do
                let next = moveBots curr dir

                match gScore.TryGetValue next with
                | true, oldG when ng >= oldG -> ()
                | _ ->
                    gScore[next] <- ng
                    let nh = heuristic next
                    pq.Enqueue(next, (ng + nh, nh))

            aStar ()

    aStar ()


let solve2 name = 
    let grids = getInput name
    grids |> Array.map solveSync |> Array.reduce (*)

Check.That(solve2 "Day10_sample1.txt").IsEqualTo (21L*16L*34L)

#time on
solve2 "Day10.txt"
