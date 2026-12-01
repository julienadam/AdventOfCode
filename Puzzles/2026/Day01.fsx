#time "on"
#load "../../Tools.fs"
#load "../../Tools/SeqEx.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name =
    File.ReadAllLines(getInputPath2026 name)
    |> Array.map (fun s -> Int64.Parse s)
    
let solve1 input =
    getInput input
    |> Seq.groupBy id
    |> Seq.sortByDescending (fun (size, items) -> items |> Seq.length)
    |> Seq.take 3
    |> Seq.map fst
    |> SeqEx.product64

Check.That(solve1 "Day01_sample1.txt").IsEqualTo(186276L)

solve1 "Day01.txt"

let solve2 input =
    getInput input
    |> Seq.groupBy id
    |> Seq.sortBy (fun (size, items) -> items |> Seq.length)
    |> Seq.take 3
    |> Seq.map fst
    |> SeqEx.product64

Check.That(solve2 "Day01_sample1.txt").IsEqualTo(193050L)

solve2 "Day01.txt"
