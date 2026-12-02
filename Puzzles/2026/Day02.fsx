#time "on"
#load "../../Tools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllText(getInputPath2026 name)

let distances = [
    ('r','o'), 1; ('o','y'), 1; ('y','g'), 1; ('g','b'), 1; ('b','v'), 1; ('v','r'), 1
    ('r','y'), 2; ('o','g'), 2; ('y','b'), 2; ('g','v'), 2; ('b','r'), 2; ('v','o'), 2
    ('r','g'), 3; ('o','b'), 3; ('y','v'), 3; ('g','r'), 3; ('b','o'), 3; ('v','y'), 3
    ('r','b'), 4; ('o','v'), 4; ('y','r'), 4; ('g','o'), 4; ('b','y'), 4; ('v','g'), 4
    ('r','v'), 5; ('o','r'), 5; ('y','o'), 5; ('g','y'), 5; ('b','g'), 5; ('v','b'), 5
    ('r','r'), 6; ('o','o'), 6; ('y','y'), 6; ('g','g'), 6; ('b','b'), 6; ('v','v'), 6 ] |> Map.ofList

let calcDistance (text:string) =
    let input = "r" + text
    input 
    |> Seq.pairwise 
    |> Seq.map (fun s -> distances |> Map.find s)
    |> Seq.sum

Check.That(calcDistance "obbvb").IsEqualTo(16L)
Check.That(calcDistance "roygbv").IsEqualTo(11L)
Check.That(calcDistance "vbgyor").IsEqualTo(30L)
Check.That(calcDistance "vvvvvv").IsEqualTo(35L)

let solve1 input =
    let input = getInput input |> Dump
    calcDistance input

// solve1 "Day02.txt"

let reorder (text:string) =
    let byLetter = text |> Seq.groupBy id |> Seq.map (fun (g, items) -> g, items |> Seq.length) |> Map.ofSeq
    let rearranged = 
        new String('r', match byLetter |> Map.tryFind 'r' with | Some d -> d | None -> 0 ) 
        + new String('v', match byLetter |> Map.tryFind 'v' with | Some d -> d | None -> 0 ) 
        + new String('b', match byLetter |> Map.tryFind 'b' with | Some d -> d | None -> 0 )
        + new String('g', match byLetter |> Map.tryFind 'g' with | Some d -> d | None -> 0 )
        + new String('y', match byLetter |> Map.tryFind 'y' with | Some d -> d | None -> 0 )
        + new String('o', match byLetter |> Map.tryFind 'o' with | Some d -> d | None -> 0 )
    rearranged |> Dump

let calcDistance2 = reorder >> calcDistance

Check.That(calcDistance2 "rybryb").IsEqualTo(32L) 
Check.That(calcDistance2 "vrvbvg").IsEqualTo(33L) 
Check.That(calcDistance2 "groovyyoyo").IsEqualTo(55L)
Check.That(calcDistance2 "roygbvroygbvroygbv").IsEqualTo(103)

let solve2 input =
    let input = getInput input |> Dump
    calcDistance2 input

solve2 "Day02.txt"