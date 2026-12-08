#time "on"
#load "../../Tools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllLines(getInputPath2026 name)

let rec grow (current:string) n targetSize =
    let letters = current.Substring(n-1, n)
    let next = current + String (letters.ToCharArray() |> Array.rev)
    if next.Length >= targetSize then
        next
    else 
        grow next (n+1) targetSize

let solve1 name =
    let input = getInput name
    let seed = input[0].Substring(6)
    let start = input[1].Substring(16) |> int
    let length = input[2].Substring(17) |> int
    printfn $"Seed: {seed}"
    printfn $"Start: {start}"
    printfn $"Length: {length}"

    let expanded = grow seed 1 (start+length)
    expanded.Substring(start-1, length)

Check.That(solve1 "Day08_sample1.txt").IsEqualTo("dceacbed")

solve1 "Day08.txt"

let solve2 name =
    let input = getInput name
    let seed = input[0].Substring(6)
    let start = 100000000000000L + (input[1].Substring(16) |> int64)
    let length = input[2].Substring(17) |> int
    printfn $"Seed: {seed}"
    printfn $"Start: {start}"
    printfn $"Length: {length}"

    let startPos step = (seed.Length |> int64) + step * (step - 1L) / 2L

    // Precompute the start position of all steps
    let max = start + (length |> int64)
    let stepStartPositions = new System.Collections.Generic.List<int64>(
        Seq.initInfinite id 
        |> Seq.map (fun i -> if i = 0 then 0L else startPos i)
        |> Seq.takeWhile (fun i -> i < max))
    stepStartPositions.Add(startPos stepStartPositions.Count)
    let stepStartPositions = stepStartPositions |> Seq.toArray
    
    // Find recursively the character at index
    let rec findAt (index:int64) =
        let step = (stepStartPositions |> Array.findIndex (fun i -> i > index)) - 1
        match step |> int64, index - stepStartPositions[step] with
        | 0L, idx -> 
            seed[idx |> int]
        | step, posInStep ->
            let nextIndex = step - 1L + step - (posInStep + 1L)
            findAt nextIndex

    let mutable s = ""
    for i = 0 to length - 1 do
        let index = start + (i |> int64) - 1L
        s <- s + (findAt index).ToString()
        printfn $"{s}"
    s

Check.That(solve2 "Day08_sample1.txt").IsEqualTo "edebcaac"

#time on
solve2 "Day08.txt"
