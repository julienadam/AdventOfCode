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

Check.That(solve1 "Day03_sample1.txt").IsEqualTo(1)
Check.That(solve1 "Day03_sample2.txt").IsEqualTo(1)
Check.That(solve1 "Day03_sample3.txt").IsEqualTo(1)
Check.That(solve1 "Day03_sample4.txt").IsEqualTo(1)
Check.That(solve1 "Day03_sample5.txt").IsEqualTo(2)
Check.That(solve1 "Day03_sample6.txt").IsEqualTo(2)
Check.That(solve1 "Day03_sample7.txt").IsEqualTo(2)
Check.That(solve1 "Day03_sample8.txt").IsEqualTo(2)
Check.That(solve1 "Day03_sample9.txt").IsEqualTo(5)
Check.That(solve1 "Day03_sample10.txt").IsEqualTo(30)

solve1 "Day03.txt"