#time "on"
#load "../../Tools.fs"
#load "../../Tools/Array2DTools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent
open Array2DTools

let getInput name = 
    File.ReadAllLines(getInputPath2026 name) 
    |> array2D
    |> Array2D.map (fun c -> match c with | '#' -> true | '.' -> false |_ -> failwithf "not a tree or ground")

// for each tree
// look for trees present on the same row on the right of the tree
// check if there's a tree on the bottom right and on the bottom left of the square
// rinse and repeat for all points

let solve1 input =
    let grid = getInput input
    let mutable squares = 0
    grid |> Array2D.iteri (fun r c v -> 
        if v && c < (grid |> maxC) && r < (grid |> maxR) then
            for c' = c + 1 to grid |> maxC do
                if grid[r,c'] then
                    let d = c'-c
                    if r+d <= (grid |> maxR) && grid[r+d, c] && grid[r+d,c'] then
                        squares <- squares + 1
    )
    squares

// Check.That(solve1 "Day03_sample1.txt").IsEqualTo(1)
// Check.That(solve1 "Day03_sample2.txt").IsEqualTo(1)
// Check.That(solve1 "Day03_sample3.txt").IsEqualTo(1)
// Check.That(solve1 "Day03_sample4.txt").IsEqualTo(1)
// Check.That(solve1 "Day03_sample5.txt").IsEqualTo(2)
// Check.That(solve1 "Day03_sample6.txt").IsEqualTo(2)
// Check.That(solve1 "Day03_sample7.txt").IsEqualTo(2)
// Check.That(solve1 "Day03_sample8.txt").IsEqualTo(2)
// Check.That(solve1 "Day03_sample9.txt").IsEqualTo(5)
// Check.That(solve1 "Day03_sample10.txt").IsEqualTo(30)

// solve1 "Day03.txt"

let solve2 name =
    let trees = 
        File.ReadLines(getInputPath2026 name) 
        |> Seq.indexed
        |> Seq.collect (fun (r,l) ->
            seq {
                for c = 0 to l.Length - 1 do
                    if l[c] = '#' then
                        yield r,c
            }
        )
        |> Seq.toArray
    let map = trees |> Set.ofArray
    
    // for each tree T1 in the sorted list
    // test every tree T2 after itself
    // make sure T2 is on a column located to the right of T1
    // compute dr and dc
    // check that the other 2 corners exist by applying dr and dc to T1's location
    // if both are a match, we have a square
    let mutable squares = 0
    for i = 0 to trees.Length - 2 do
        let r1,c1 = trees[i]
        for j = i + 1 to trees.Length - 1 do
            let r2,c2 = trees[j]
            if c2 > c1 && r2 >= r1 then
                let dr = r2 - r1
                let dc = c2 - c1
                if map |> Set.contains (r1+dc, c1-dr) && map |> Seq.contains (r2+dc, c2-dr) then
                    squares <- squares + 1
                    // printfn $"Square found at ({r1},{c1}) ({r2},{c2}) ({r1+dc}, {c1-dr}) ({r2+dc}, {c2-dr})"
    squares


// Check.That(solve2 "Day03_sample1.txt").IsEqualTo(1)
// Check.That(solve2 "Day03_rot1.txt").IsEqualTo(1)
// Check.That(solve2 "Day03_rot2.txt").IsEqualTo(1)
// Check.That(solve2 "Day03_rot3.txt").IsEqualTo(1)
// Check.That(solve2 "Day03_rot4.txt").IsEqualTo(6)
// Check.That(solve2 "Day03_rot5.txt").IsEqualTo(6)
// Check.That(solve2 "Day03_rot6.txt").IsEqualTo(5)
// Check.That(solve2 "Day03_rot7.txt").IsEqualTo(196)

solve2 "Day03.txt"