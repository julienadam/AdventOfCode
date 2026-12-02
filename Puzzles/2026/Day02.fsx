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

solve1 "Day02.txt"
