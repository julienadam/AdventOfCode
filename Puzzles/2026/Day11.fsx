#time "on"
#load "../../Tools.fs"
#r "nuget: NFluent"

open System
open System.IO
open AdventOfCode
open Checked
open NFluent

let getInput name = File.ReadAllLines(getInputPath2026 name)

let solve1 input =
    getInput input |> Dump

solve1 "Day11_sample1.txt"
