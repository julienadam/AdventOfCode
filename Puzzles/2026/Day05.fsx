#time "on"
#load "../../Tools.fs"
#load "../../Tools/SeqEx.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllText(getInputPath2026 name)
let reExtractButtons = new System.Text.RegularExpressions.Regex("\[([^\]]+)\]")

type Button =
    | Octal
    | Backspace
    | DivideBy of int64
    | MultiplyBy of int64
    | Replace of int64 * int64
    | Number of int64

let apply button value =
    match (button,value) with 
    | Number n, 0L -> n
    | Number n, _ -> value * 10L + n
    | MultiplyBy n, _ -> value * n
    | DivideBy n, _ -> value / n
    | Backspace, 0L -> 0L
    | Backspace, _ -> value / 10L
    | Replace (from, to'), _ -> value.ToString().Replace($"{from}", $"{to'}") |> int64 // not pretty but should do the trick
    | Octal, _ -> Convert.ToString(value, 8) |> int64 // need a better implementation but let's try that first

Check.That(apply (Number 1) 0L).IsEqualTo(1L)
Check.That(apply (Number 1) 1L).IsEqualTo(11L)
Check.That(apply (Number 1) 10L).IsEqualTo(101L)
Check.That(apply (Number 9) 0L).IsEqualTo(9L)
Check.That(apply (MultiplyBy 1) 10L).IsEqualTo(10L)
Check.That(apply (MultiplyBy 1) 0L).IsEqualTo(0L)
Check.That(apply (MultiplyBy 10) 10L).IsEqualTo(100L)
Check.That(apply (DivideBy 2) 10L).IsEqualTo(5L)
Check.That(apply (DivideBy 2) 5L).IsEqualTo(2L)
Check.That(apply (DivideBy 2) 2L).IsEqualTo(1L)
Check.That(apply (DivideBy 2) 1L).IsEqualTo(0L)
Check.That(apply Backspace 0L).IsEqualTo(0L)
Check.That(apply Backspace 1L).IsEqualTo(0L)
Check.That(apply Backspace 123L).IsEqualTo(12L)
Check.That(apply Backspace 12L).IsEqualTo(1L)
Check.That(apply (Replace (1,2)) 12L).IsEqualTo(22L)
Check.That(apply (Replace (1,2)) 34L).IsEqualTo(34L)
Check.That(apply (Replace (1,2)) 111L).IsEqualTo(222L)
Check.That(apply Octal 123).IsEqualTo(173L)
Check.That(apply Octal 173).IsEqualTo(255L)

let getButtonDefinition s = 
    reExtractButtons.Matches(s) 
    |> Seq.map (fun m -> m.Groups[1].Value)
    |> Seq.map (fun s -> 
        match s with
        | "oct" -> Octal
        | "bksp" -> Backspace
        | s when s.StartsWith("/") -> DivideBy (Int64.Parse (s.AsSpan().Slice(1)))
        | s when s.StartsWith("*") -> MultiplyBy (Int64.Parse (s.AsSpan().Slice(1)))
        | s when s.Contains("->") -> 
            let split = s.Split("->")
            Replace (split[0] |> int64,split[1] |> int64)
        | s -> Number (s |> int64)
    )

let solve1 input =
    let buttons = 
        getInput input 
        |> getButtonDefinition
        |> Seq.toList
    
    let visited = System.Collections.Generic.HashSet<int64>()
    visited.Add(0L) |> ignore
    let mutable v = 0L
    for b1 in buttons do
        // printfn $"{b1}"
        let v1 = 0L |> apply b1
        visited.Add(v1) |> ignore
        for b2 in buttons do
            // printfn $"{b1} then {b2}"
            let v2 = v1 |> apply b2
            visited.Add(v2) |> ignore
            for b3 in buttons do
                // printfn $"{b1} then {b2} then {b3}"
                let v3 = v2 |> apply b3
                visited.Add(v3) |> ignore

    visited |> Seq.sum

Check.That(solve1 "Day05_sample1.txt").IsEqualTo(4268L)

#time on
solve1 "Day05.txt"

// Part 2

let apply2 button value =
    let next = apply button value
    if next > 9999L then value else next

// get set of untested buttons for current number, if current number is unknown, use the full set of buttons
// for each untested button
//   apply button to value, remove button from current number's set of untested buttons and recurse with new value
open  System.Collections.Generic

let solve2 name = 
    let buttons = 
        getInput name 
        |> getButtonDefinition
        |> Set.ofSeq

    let visited = Dictionary<int64, Set<Button>>()

    let rec pushButtons current =
        match visited.TryGetValue current with
        | false, _ -> visited[current] <- buttons
        | _ -> ()

        while visited[current].Count > 0 do
            let b = visited[current] |> Seq.head
            let newV = apply2 b current
            visited[current] <- visited[current] |> Set.remove b
            pushButtons newV

        ()    
    pushButtons 0L
    visited |> Seq.sumBy (fun kvp -> kvp.Key)

#time on
Check.That(solve2 "Day05_sample1.txt").IsEqualTo(35332647L)

#time on
solve2 "Day05.txt"