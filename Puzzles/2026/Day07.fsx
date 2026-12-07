#time "on"
#load "../../Tools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllLines(getInputPath2026 name)

type Instruction =
    | At of int64 * int64
    | From of int64 * int64 * string
    | Between of string * string

let parseLine (l:string) =
    let split = l.Split(" ")
    match split[1], split[2] with
    | "is", "at" -> 
        let n = split[3].Split ","
        split[0], At (n[0] |> int64, n[1] |> int64)
    | "is", "between" ->
        split[0], Between (split[3], split[5])
    | "is", _ -> 
        let n = split[2].Split ","
        split[0], From (n[0] |> int64, n[1] |> int64, split[4])
    | _ -> failwithf $"Invalid line {l}"

let solve1 input =
    let input = 
        getInput input 
        |> Seq.map parseLine
        |> Map.ofSeq

    // let shovel = input["SHOVEL"]

    let rec findPos location =
        let location = input[location]
        match location with
        | At(r,c) -> r,c
        | From(r,c,loc) ->
            let rLoc, cLoc = findPos loc
            rLoc + r, cLoc + c
        | Between(locA, locB) -> 
            let rA, cA = findPos locA
            let rB, cB = findPos locB
            (rB - rA) / 2L + rA, (cB - cA) / 2L + cA
    
    findPos "SHOVEL"

Check.That(solve1 "Day07_sample1.txt").IsEqualTo((10185L,13797L))

#time on
solve1 "Day07.txt"
