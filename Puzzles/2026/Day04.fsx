#time "on"
#load "../../Tools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllLines(getInputPath2026 name)

type MatchType = | Partial | Total | No

let isMatch (instructions:char list) (barcode:string) =
    let isPartialMatch = Seq.zip instructions barcode |> Seq.forall (fun (c1,c2) -> c2 = '?' || c1 = c2)
    if isPartialMatch then
        let isTotalMatch = 
            barcode |> Seq.indexed |> Seq.exists (fun (i, c) -> 
                match c with
                | '?' -> false
                | x -> if x = instructions[i%instructions.Length] then false else true
            ) |> not
        if isTotalMatch then Total else Partial
    else 
        No

Check.That(isMatch ['r'] "???").IsEqualTo(Total)
Check.That(isMatch ['r'] "?r?").IsEqualTo(Total)
Check.That(isMatch ['r'] "rrr").IsEqualTo(Total)
Check.That(isMatch ['r'] "vrr").IsEqualTo(No)
Check.That(isMatch ['r'] "?v?").IsEqualTo(Partial)
Check.That(isMatch ['r';'v'] "rvrr").IsEqualTo(Partial)
Check.That(isMatch ['r';'v'] "rvr").IsEqualTo(Total)
Check.That(isMatch ['r';'v'] "rvrv").IsEqualTo(Total)
Check.That(isMatch ['r';'v'] "r???r").IsEqualTo(Total)
Check.That(isMatch ['r';'v'] "rgvr").IsEqualTo(No)

let colors = "roygbv"

let findShortestInstructionSet (barcode:string) =
    let mutable bestCandidate = []
    let mutable bestLength = Int32.MaxValue;
    let rec search (instructions:char list) =
        if instructions.IsEmpty then
            if barcode[0] = '?' then
                for c in colors do
                    search [c]
            else
                search [barcode[0]]
        else if instructions.Length >= bestLength then
            ()
        else 
            match isMatch instructions barcode with
            | No -> ()
            | Total -> 
                if instructions.Length < bestLength then
                    bestLength <- instructions.Length
                    bestCandidate <- instructions
            | Partial ->
                for c in colors do
                    let next = List.append instructions [c]
                    search next
        ()
    search []
    bestLength

Check.That(findShortestInstructionSet "rgbrgbrgbr").IsEqualTo(3)
Check.That(findShortestInstructionSet "?rv").IsEqualTo(2)
Check.That(findShortestInstructionSet "o??v???y").IsEqualTo(5)
Check.That(findShortestInstructionSet "??bg?v??").IsEqualTo(4)
Check.That(findShortestInstructionSet "??b?????").IsEqualTo(1)
Check.That(findShortestInstructionSet "???").IsEqualTo(1)

let solve1 input =
    getInput input 
    |> Seq.sumBy findShortestInstructionSet

Check.That(solve1 "Day04_sample1.txt").IsEqualTo(16)

#time on
solve1 "Day04.txt"

/// This function merges 2 barcode fragments if they are compatible
let merge (a:string) (b:string) =
    let mutable sp = a.ToCharArray()
    let mutable incompatible = false
    for i = 0 to b.Length - 1 do
        if b[i] = '?' then
            ()
        else if a[i] = '?' then
            sp[i] <- b[i]
        else if a[i] = b[i] then
            ()
        else
            incompatible <- true
    if incompatible then None else Some (new String(sp))
        
Check.That(merge "rr??" "rrr?").IsEqualTo(Some "rrr?")
Check.That(merge "rr??" "rv??").IsEqualTo(None)
Check.That(merge "rr??" "??").IsEqualTo(Some "rr??")
Check.That(merge "rr??" "rrr").IsEqualTo(Some "rrr?")
Check.That(merge "rr??" "vv?").IsEqualTo(None)

/// Folds 2 merged barcode fragments, if either is None then None.
/// Otherwise return the merged fragments
let folder a b =
    match a, b with
    | Some x, Some y -> merge x y
    | _ -> None 

/// chunk the barcode in fragments, starting with fragments of size 1, and merge them
/// if the result is valid, we have a candidate solution
/// the sequence keeps producing candidates of increasing size
/// until we reach the whole barcode
let refine (barcode:string) =
    let mutable size = 1
    seq {
        for _ = 0 to barcode.Length - 1 do
            let startState = new String('?', size) |> Some
            let folded = 
                barcode 
                |> Seq.chunkBySize size
                |> Seq.map (fun chunk -> new String(chunk) |> Some)
                |> Seq.fold folder startState
            match folded with
            | Some candidate ->
                // printfn $"Candidate at size {size} found : {candidate}"
                yield candidate
            | None ->
                // printfn $"No candidate for size {size}. Incrementing"
            
            size <- size + 1
    }

/// Verifies that the instructions are a solution for the barcode
/// but the instructions can contain '?'
let isTotalMatch (instructions:string) (barcode:string) =
    barcode |> Seq.indexed |> Seq.exists (fun (i, barcodeChar) -> 
        match barcodeChar with
        | '?' -> false
        | c -> if instructions[i%instructions.Length] = '?' || c = instructions[i%instructions.Length] then false else true
    ) |> not

/// Takes a candidate fragment and tries to replace the '?' with every possible combination
/// if we can find a candidate with no '?' left, we have found a solution
let validate (candidate:string) (barcode:string) = 
    let rec valid (curr:string) =
        match curr.IndexOf('?') with
        | -1 -> Some curr
        | i ->
            let found = 
                colors 
                |> Seq.tryPick(fun color -> 
                    let mutable x = curr.ToCharArray()
                    x[i] <- color
                    let cand = new String(x)
                    // printfn $"trying {cand}"
                    if isTotalMatch cand barcode then
                        Some cand
                    else
                        None
                )
            match found with
            | Some cand -> valid cand
            | None -> None
    valid candidate

let solve2 name =
    let input = File.ReadAllText(getInputPath2026 name).Replace("\n", "")
    let result = refine input |> Seq.pick (fun m -> 
        validate m input
    )
    printfn $"Match {result} of size {result.Length}"
    result.Length

solve2 "Day04_sample2.txt"

#time on
solve2 "Day04.txt"