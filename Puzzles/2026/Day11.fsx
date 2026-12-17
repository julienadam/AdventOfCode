#time "on"
#load "../../Tools.fs"
#load "../../Tools/Ranges.fs"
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


type Val = 
    | Acc 
    | Constant of int64

type Op = 
    | Add of Val * Val
    | Substract of Val * Val

type Cond =
    | GreaterThan of int64
    | LessThan of int64

type Instruction =
    | Operation of Op
    | Conditional of Cond * Op

let parseLine2 (l:string) = 
    match l.Split(" ") with
    | [| "acc"; "="; "acc"; "+"; Int64 i1; "if"; "acc"; "<"; Int64 i2 |] -> Conditional (LessThan i2, Add (Acc, Constant i1))
    | [| "acc"; "="; "acc"; "-"; Int64 i1; "if"; "acc"; "<"; Int64 i2 |] -> Conditional (LessThan i2, Substract (Acc, Constant i1))
    | [| "acc"; "="; Int64 i1; "-"; "acc"; "if"; "acc"; "<"; Int64 i2 |] -> Conditional (LessThan i2, Substract (Constant i1, Acc))
    | [| "acc"; "="; "acc"; "+"; Int64 i1; "if"; "acc"; ">"; Int64 i2 |] -> Conditional (GreaterThan i2, Add (Acc, Constant i1))
    | [| "acc"; "="; "acc"; "-"; Int64 i1; "if"; "acc"; ">"; Int64 i2 |] -> Conditional (GreaterThan i2, Substract (Acc, Constant i1))
    | [| "acc"; "="; Int64 i1; "-"; "acc"; "if"; "acc"; ">"; Int64 i2 |] ->  Conditional (GreaterThan i2, Substract (Constant i1, Acc))
    | [| "acc"; "="; "acc"; "-"; Int64 i1 |] -> Operation (Substract (Acc, Constant i1))
    | [| "acc"; "="; "acc"; "+"; Int64 i1 |] -> Operation (Add (Acc, Constant i1))
    | [| "acc"; "="; Int64 i1; "-"; "acc" |] -> Operation (Substract (Constant i1, Acc))
    | [| "acc"; "="; Int64 i1; "+"; "acc" |] -> Operation (Add (Constant i1, Acc))
    | _ -> failwithf $"invalid input : {l}"


open Ranges

let solve2 input =
    let instructions = 
        getInput input
        |> Array.map parseLine2

    let apply (range:Ranges.Range64) (instruction:Instruction) =
        [
            match instruction with
            | Conditional (LessThan i2, Add (Acc, Constant i1)) ->
                // condition is true i.e. less than i2
                match range.Intersection { Start = Int64.MinValue; End = i2 - 1L} with
                | Some r -> yield r.Offset -i1 | None -> ()
                match range.Intersection { Start = i2; End = Int64.MaxValue} with
                | Some r -> yield r | None -> ()
                // condition is false i.e. greater than or equal to i2
                // yield 
                    
                // acc = acc + 48 if acc < 460
            | Operation (Add (Constant i, Acc)) -> yield range.Offset -i
            | Operation (Add (Acc, Constant i)) -> yield range.Offset -i
            | Operation (Substract (Acc, Constant i)) -> yield range.Offset i
            | Operation (Substract (Constant i, Acc)) -> yield { Start = -range.End + i; End = -range.Start + i}
            | _ -> ()
            yield range
        ]

    instructions 
    |> Seq.rev
    |> Seq.fold (fun ranges instruction -> ranges |> Seq.collect (fun r -> apply r instruction)) [Range64.Create 2026L 2026L]
    |> Seq.toArray |> Dump |> ignore

solve2 "Day11_sample1.txt"

    // acc = acc + 48 if acc < 460
    // acc = 1538 - acc
    // acc = 2109 - acc if acc > 1055
    // acc = acc + 513
    // acc = acc + -8 if acc > 1554
    // acc = 3937 - acc
    // acc = 4773 - acc if acc > 2385
    // acc = acc + 1 if acc > 2380
    // acc = 4765 - acc if acc < 2382
    // acc = acc + -1 if acc < 2384
    // acc = 4769 - acc if acc < 2385
    // acc = acc + -359


    // Looks like an interval problem.
    // Need to change the parsing
    
