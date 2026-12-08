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

open System.Diagnostics

let solve2 name =
    let sw = Stopwatch.StartNew()
    let input = getInput name
    let seed = input[0].Substring(6)
    let start = 100000000000000L + (input[1].Substring(16) |> int64)
    let length = input[2].Substring(17) |> int

    let rec findAt (i:int64) = 
        if i < seed.Length then 
            seed[i |> int]
        else 
            // Use maths to get the current step
            let s = seed.Length |> float
            let i' = i |> float
            let n = (Math.Sqrt(8.0*(i' - s) + 1.0) - 1.0) / 2.0 |> int64
            let nextIndex = n * (n + 5L) / 2L - i + (seed.Length |> int64)
            findAt nextIndex
        
    let mutable s = ""
    for i = 0 to length - 1 do
        let index = start + (i |> int64) - 1L
        s <- s + (findAt index).ToString()
        // printfn $"{s}"
    printfn $"Total {sw.Elapsed}"
    s

Check.That(solve2 "Day08_sample1.txt").IsEqualTo "edebcaac"

#time on
solve2 "Day08.txt"
