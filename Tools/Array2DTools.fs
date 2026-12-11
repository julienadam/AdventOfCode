namespace AdventOfCode

module Array2DTools =

    let tryGetUp row col (grid:'a[,]) =
        if row > 0 then
            Some ((row - 1), col, grid[(row - 1), col])
        else
            None

    let tryGetDown row col (grid:'a[,]) =
        if row < ((grid |> Array2D.length1) - 1) then
            Some ((row + 1), col, grid[(row + 1), col])
        else
            None

    let tryGetLeft row col (grid:'a[,]) =
        if col > 0 then
            Some (row, (col - 1), grid[row, (col - 1)])
        else
            None

    let tryGetRight row col (grid:'a[,]) =
        if col < ((grid |> Array2D.length2) - 1) then
            Some (row, (col + 1), grid[row, (col + 1)])
        else
            None

    let getAdjacent row col (grid:'a[,]) = seq {
        if row > 0 then
            yield ((row - 1), col, grid[(row - 1), col])
        if row < ((grid |> Array2D.length1) - 1) then
            yield ((row + 1), col, grid[(row + 1), col])
        if col > 0 then
            yield (row, (col - 1), grid[row, (col - 1)])
        if col < ((grid |> Array2D.length2) - 1) then
            yield (row, (col + 1), grid[row, (col + 1)])
    }

    let getAdjacentCoords row col rowLength colLength = seq {
        if row > 0 then
            yield ((row - 1), col)
        if row < rowLength - 1 then
            yield ((row + 1), col)
        if col > 0 then
            yield (row, (col - 1))
        if col < colLength - 1 then
            yield (row, (col + 1))
    }

    let getAdjacentCoordsDiagUp row col _ colLength = seq {
        if row > 0 && col > 0 then
           yield ((row - 1), (col - 1))
        if row > 0 then
            yield ((row - 1), col)
        if row > 0 && col < colLength - 1 then
           yield ((row - 1), (col + 1))
    }

    let getAdjacentCoordsDiagLeftRight row col _ colLength = seq {
        if col > 0 then
            yield (row, (col - 1))
        if col < colLength - 1 then
            yield (row, (col + 1))
    }

    let getAdjacentCoordsDiagDown (row:int) (col:int) (rowLength:int) (colLength:int) = seq {
        if row < (rowLength - 1) && (col > 0) then
            yield ((row + 1), (col - 1))
        if row < rowLength - 1 then
            yield ((row + 1), col)
        if row <(rowLength - 1) && col < (colLength - 1) then
            yield ((row + 1), (col + 1))
    }
    
    let getAdjacentCoordsDiags row col rowLength colLength = seq {
        yield! getAdjacentCoordsDiagUp row col rowLength colLength
        yield! getAdjacentCoordsDiagLeftRight row col rowLength colLength
        yield! getAdjacentCoordsDiagDown row col rowLength colLength
    }

    let getAdjacentWithDiagonals row col (grid:'a[,]) =
        let rowLength = grid |> Array2D.length1
        let colLength = grid |> Array2D.length2
        seq {
            yield! getAdjacentCoordsDiagUp row col rowLength colLength |> Seq.map (fun (r,c) -> (r,c,grid[r,c]))
            yield! getAdjacentCoordsDiagLeftRight row col rowLength colLength |> Seq.map (fun (r,c) -> (r,c,grid[r,c]))
            yield! getAdjacentCoordsDiagDown row col rowLength colLength |> Seq.map (fun (r,c) -> (r,c,grid[r,c]))
        }
    
    let getAdjacentValues row col (grid:'a[,]) = seq {
        if row > 0 then
            yield grid[(row - 1), col]
        if row < ((grid |> Array2D.length1) - 1) then
            yield grid[(row + 1), col]
        if col > 0 then
            yield grid[row, (col - 1)]
        if col < ((grid |> Array2D.length2) - 1) then
            yield grid[row, (col + 1)]
    }

    let getAdjacentValuesWithDirs row col (grid:'a[,]) = seq {
        if row > 0 then
            yield Up, grid[(row - 1), col]
        if row < ((grid |> Array2D.length1) - 1) then
            yield Down, grid[(row + 1), col]
        if col > 0 then
            yield Left, grid[row, (col - 1)]
        if col < ((grid |> Array2D.length2) - 1) then
            yield Right, grid[row, (col + 1)]
    }
    
    let getAdjacentValuesWithDiagonal row col (grid:'a[,]) = seq {
        yield! getAdjacentValues row col grid
        if row > 0 && col < ((grid |> Array2D.length2) - 1) then
            yield grid[(row - 1), (col + 1)]
        if row <((grid |> Array2D.length1) - 1) && col > 0 then
            yield grid[(row + 1), (col - 1)]
        if row <((grid |> Array2D.length1) - 1) && col < ((grid |> Array2D.length2) - 1) then
            yield grid[(row + 1), (col + 1)]
        if row > 0 && col > 0 then
            yield grid[(row - 1), (col - 1)]
    }
    
    // MISSING A DIAGONAL !
    //let getAdjacentWithDiagonals row col (grid:'a[,]) = seq {
    //    yield! getAdjacent row col (grid:'a[,])
    //    if row > 0 && col < ((grid |> Array2D.length2) - 1) then
    //        yield ((row - 1), (col + 1), grid.[(row - 1), (col + 1)])
    //    if row <((grid |> Array2D.length1) - 1) && col > 0 then
    //        yield ((row + 1), (col - 1), grid.[(row + 1), (col - 1)])
    //    if row <((grid |> Array2D.length1) - 1) && col < ((grid |> Array2D.length2) - 1) then
    //        yield ((row + 1), (col + 1), grid.[(row + 1), (col + 1)])
    //}

    let enumArray2d (array:'a[,]) = seq {
        for i = 0 to (array |> Array2D.length1) - 1 do
            for j = 0 to (array |> Array2D.length2) - 1 do
                yield i,j, array[i,j]
    }

    let exists (filter:int * int * 'a -> bool) (grid: 'a[,]) = 
        enumArray2d grid |> Seq.exists filter

    let tryPicki (filter: int -> int -> 'a -> Option<'b>) (grid: 'a[,]) = seq {
                                                                            for r = 0 to (grid |> Array2D.length1) - 1 do
                                                                                for c = 0 to (grid |> Array2D.length2) - 1 do
                                                                                    let v = grid[r, c]
                                                                                    match filter r c v with
                                                                                    | Some b -> yield r, c, b
                                                                                    | None -> ()
                                                                        }


    let filteri (filter: int -> int -> 'a -> bool) (grid:'a[,]) = seq {
                                                                      for r = 0 to (grid |> Array2D.length1) - 1 do
                                                                          for c = 0 to (grid |> Array2D.length2) - 1 do
                                                                              let v = grid[r,c]
                                                                              if filter r c v then
                                                                                  yield r,c, v
                                                                  }

    let countWhere (filter: int -> int -> 'a -> bool) (grid:'a[,]) =
        let mutable count = 0
        for r = 0 to (grid |> Array2D.length1) - 1 do
            for c = 0 to (grid |> Array2D.length2) - 1 do
                let v = grid[r,c]
                if filter r c v then
                    count <- count + 1
        count
    
    
    let findi (filter: int -> int -> 'a -> bool) (grid:'a[,]) = 
        grid |> filteri filter |> Seq.head
    //
    // let iteri (filter: int -> int -> 'a -> bool) (grid:'a[,]) = 
    //     grid |> filteri filter |> Seq.head
    //
    let tryFindi (filter: int -> int -> 'a -> bool) (grid:'a[,]) = 
        grid |> filteri filter |> Seq.tryHead

    let printGrid (grid:'a[,]) =
        for i in [0..grid.GetLength(0) - 1] do
            for j in [0..grid.GetLength(1) - 1] do
                printf $"{grid[i,j]}"
            printfn ""
        grid
    
    let printGridCustom dataToChar (grid:'a[,]) =
        for i in [0..grid.GetLength(0) - 1] do
            for j in [0..grid.GetLength(1) - 1] do
                printf $"%c{dataToChar grid[i,j]}"
            printfn ""
        grid

    let printGridCustomStr dataToStr (grid:'a[,]) =
        for i in [0..grid.GetLength(0) - 1] do
            for j in [0..grid.GetLength(1) - 1] do
                printf $"%s{dataToStr grid[i,j]}"
            printfn ""
        grid

    let printGridCustom2 dataToChar (grid:'a[,]) =
        for i in [0..grid.GetLength(0) - 1] do
            for j in [0..grid.GetLength(1) - 1] do
                printf $"%c{dataToChar grid[i,j] i j}"
            printfn ""
        grid

    let inline lenR grid = (grid |> Array2D.length1)
    let inline lenC grid = (grid |> Array2D.length2)
    let inline maxR grid = (lenR grid) - 1
    let inline maxC grid = (lenC grid) - 1
    let inline transpose grid = Array2D.init (grid |> lenC) (grid |> lenR) (fun r c -> grid[c,r])
    
    let inline rotate (grid:'a[,]) =
        let target = Array2D.zeroCreate<'a> (grid |> Array2D.length2) (grid |> Array2D.length1)
        grid |> Array2D.iteri (fun i j v -> target[j, (grid |> Array2D.length2) - i - 1] <- v)
        target

    let inline flipV grid =
        Array2D.init<'a> (grid |> Array2D.length1) (grid |> Array2D.length2) (fun r c -> grid[r, (grid |> Array2D.length1) - c - 1])
        
    let isInBounds r c grid = r >= 0 && r <= (maxR grid) && c >= 0 && c <= (maxC grid)
