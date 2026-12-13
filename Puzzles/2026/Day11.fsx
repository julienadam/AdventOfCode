#time "on"
#load "../../Tools.fs"
#r "nuget: NFluent"
#r "nuget: FSharp.Collections.ParallelSeq"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllLines(getInputPath2026 name)

let (|Int|) (str: string) : int = str |> int
let (|Int64|) (str: string) : int64 = str |> int64

let parseLine (l:string) = 
    match l.Split(" ") with
    | [| "acc"; "="; "acc"; "+"; Int64 i1; "if"; "acc"; "<"; Int64 i2 |] -> fun acc -> if acc < i2 then acc + i1 else acc
    | [| "acc"; "="; "acc"; "-"; Int64 i1; "if"; "acc"; "<"; Int64 i2 |] -> fun acc -> if acc < i2 then acc - i1 else acc
    | [| "acc"; "="; Int64 i1; "-"; "acc"; "if"; "acc"; "<"; Int64 i2 |] -> fun acc -> if acc < i2 then i1 - acc else acc
    | [| "acc"; "="; "acc"; "+"; Int64 i1; "if"; "acc"; ">"; Int64 i2 |] -> fun acc -> if acc > i2 then acc + i1 else acc
    | [| "acc"; "="; "acc"; "-"; Int64 i1; "if"; "acc"; ">"; Int64 i2 |] -> fun acc -> if acc > i2 then acc - i1 else acc
    | [| "acc"; "="; Int64 i1; "-"; "acc"; "if"; "acc"; ">"; Int64 i2 |] -> fun acc -> if acc > i2 then i1 - acc else acc
    | [| "acc"; "="; "acc"; "-"; Int64 i1 |] -> fun acc -> acc - i1
    | [| "acc"; "="; "acc"; "+"; Int64 i1 |] -> fun acc -> acc + i1
    | [| "acc"; "="; Int64 i1; "-"; "acc" |] -> fun acc -> i1 - acc
    // | [| "acc"; "="; Int64 i1; "+"; "acc" |] -> fun acc -> i1 + acc
    | _ -> failwithf $"invalid input : {l}"
    
let solve1 input =
    getInput input
    |> Seq.map parseLine
    |> Seq.fold (fun acc f -> f acc) 2026

Check.That(solve1 "Day11_sample1.txt").IsEqualTo 3545L

solve1 "Day11.txt"

open System.Threading
open FSharp.Collections.ParallelSeq

let solve2 input =
    let instructions = 
        getInput input
        |> Array.map parseLine

    // Looks like an interval problem.
    // Need to change the parsing
    0
