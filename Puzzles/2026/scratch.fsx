
let solve2 name =
    // Start from the repaired grid
    let grid = getInput name |> repair
    grid |> printGrid

    // Size of the target path    
    let targetSize = grid |> Array2DTools.countWhere(fun r c v -> match v with | '#' -> false | _ -> true)
    
    let visited = new HashSet<(int*int)>()
    let path = new Stack<int*int>()

    let mutable maxSize = 0 
    let rec walk r c =
        visited.Add((r,c)) |> ignore
        
        path.Push(r,c)

        if path.Count > maxSize then
            maxSize <- path.Count
            printfn $"Path of size {maxSize} found"
        if path.Count >= targetSize then
            true
        else
            let availableDirections = [South;East;North;West]
            let mutable found = false
            for dir in availableDirections do
                if not found then  
                    let nr, nc = dir.Move (r,c)
                    let result = 
                        if 0 <= nr && nr <= (grid |> maxR) && 0 <= nc && nc <= (grid |> maxC) && not (visited.Contains (nr,nc))then
                            match grid[nr,nc],dir with
                            | '|', South -> walk nr nc
                            | 'L', South -> walk nr nc
                            | 'J', South -> walk nr nc
                            | '|', North -> walk nr nc
                            | 'F', North -> walk nr nc
                            | '7', North -> walk nr nc
                            | '-', West ->  walk nr nc
                            | 'F', West ->  walk nr nc
                            | 'L', West ->  walk nr nc
                            | '-', East ->  walk nr nc
                            | 'J', East ->  walk nr nc
                            | '7', East ->  walk nr nc
                            | '.', _ ->     walk nr nc
                            | _ -> false
                        else 
                            false
                    if result = true then
                        found <- true
            if found then
                true
            else
                visited.Remove(r,c) |> ignore
                path.Pop() |> ignore
                false


    if walk 0 0 then
        printfn "Path found"
        for step in path do
            printfn $"{step}"
        // rebuild the traces form the path
        let path = path |> Seq.toArray
        let rebuilt = 
            path 
                |> Seq.windowed 3 
                |> Seq.append
                    [
                        // Add the two missing triplets since we are looping
                        [|path[path.Length - 2];path[path.Length - 1];path[0]|]; 
                        [|path[path.Length - 1];path[0];path[1]|]; 
                    ]
                |> Seq.map (fun triplet -> 
                    let ppr,ppc = triplet[0]
                    let pr , pc = triplet[1]
                    let r  ,  c = triplet[2]

                    let move1 = [East;North;West;South] |> Seq.find (fun d -> d.Move(ppr,ppc) = (pr,pc))
                    let move2 = [East;North;West;South] |> Seq.find (fun d -> d.Move(pr,pc) = (r,c))
                    let tile = 
                        match move1, move2 with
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
                    pr,pc,tile
                    )

        // 
        let g = Array2D.init (grid |> lenR) (grid |> lenC) (fun r c -> 
            match rebuilt |> Seq.tryPick (fun (pr,pc,v) -> if pr=r && pc=c then Some v else None) with
            | Some v -> v
            | None -> '#'
            )
        g |> printGrid
        rebuilt |> Seq.sumBy positionedTileCost
    else
        failwith "No path found"
    
// #time on
// Check.That(solve2 "Day09_sample1.txt").IsEqualTo(662985L)

// #time on
// Check.That(solve2 "Day09_sample2.txt").IsEqualTo(2663193L)

#time on
solve2 "Day09.txt"


// For each exit point, find the possible tiles, knowing that the two points cannot be connected

// F. .7  F7  ..  These are not valid, we can't deduce anything deterministically     
// L. .J  ..  LJ  exits points are from the same direction
// but this is valid

// F.
// L.  // the exit point below cannot go right and cannot go left, so it must be -
// .F

// F.
// L.  // the exit point below cannot go straight and cannot go left, so it must be 7
// .J

// F..  One connection from left next to one connection from up
// L-J  -> J right to the connection from left            

// F-7 One connection for Up next to one from Right
// ..J  -> F left of the connection from right

// .7 One connection from Right above a connection from down
// .|   -> 7 above the connection from down
// LJ

// F7 One connection from Up above a connection from Left
// |.   -> L below the connection from up
// L.

