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
        let instruction = input[location]
        match instruction with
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

#r "nuget: Microsoft.Z3"
open Microsoft.Z3

type Instruction2 =
    | Location of string * int * int
    | Offset of string * string * int * int
    | Between of string * string * string

let parse (line:string) =
    match line.Split([|" "; ","|], StringSplitOptions.None) with
    | [| a; "is"; "at"; x; y |] -> Location(a, x |> int, y |> int)
    | [| a; "is"; x; y; "from"; b |] -> Offset(a, b, x |> int, y |> int)
    | [| a; "is"; "between"; b; "and"; c |] -> Between(a, b, c)
    | _ -> failwith "invalid"

type Z3Point = 
    { X: ArithExpr; Y: ArithExpr}
    static member (+)(a: Z3Point, b: Z3Point) = { X = a.X + b.X; Y = a.Y + b.Y }
    static member (*)(k: int, p: Z3Point) = { X = k * p.X; Y = k * p.Y }

let solveZ3 target instructions =
    use ctx = new Context()
    use solver = ctx.MkSolver()
    let var name = { X = ctx.MkRealConst $"{name}_x"; Y = ctx.MkRealConst $"{name}_y"}
    let literal (x: int) (y: int) = { X = ctx.MkReal x; Y = ctx.MkReal y }
    let (===) (a: Z3Point) (b: Z3Point) = ctx.MkAnd(ctx.MkEq(a.X, b.X), ctx.MkEq(a.Y, b.Y))
    let toConstraint =
        function
        | Location(a, x, y) -> var a === literal x y
        | Offset(a, b, dx, dy) -> var a === var b + literal dx dy
        | Between(a, b, c) -> 2 * var a === var b + var c

    solver.Assert(instructions |> Array.map toConstraint)

    match solver.Check() with
    | Status.SATISFIABLE ->
        let model = solver.Model
        let p = var target
        let eval (e: ArithExpr) = (model.Eval(e, true) :?> RatNum).ToString() |> int
        eval p.X, eval p.Y
    | status -> failwith $"Solver returned: {status}"

let part2 name = 
    let input = 
        getInput name
        |> Array.map parse

    solveZ3 "X" input

part2 "Day07.txt"
