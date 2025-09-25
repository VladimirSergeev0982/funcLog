// Вариант 21

open System

let rec cycleWhile f state cond =
    if not (cond state) then
        state
    else
        cycleWhile f (f state) cond

let machineEpsilon =
    cycleWhile (fun machineEpsilon -> machineEpsilon / 2.0) 1.0 (fun machineEpsilon -> 1.0 + machineEpsilon / 2.0 > 1.0)

let abs (x: float) = if x < 0.0 then -x else x

let sign (x: float) =
    if abs x < machineEpsilon then 0
    else if x < 0.0 then -1
    else 1

let rec findRootBisection (a: float, b: float, f: (float -> int -> float), n: int) =
    let center = (a + b) / 2.0
    let centerValue = f center 0

    if abs centerValue < machineEpsilon || n <= 0 then
        center
    else if sign centerValue = sign (f a 0) then
        findRootBisection (center, b, f, n - 1)
    else
        findRootBisection (a, center, f, n - 1)

let rec findRootIterations (x0: float, l: float, f: (float -> int -> float), n: int) =
    let x0Value = f x0 0

    if abs x0Value < machineEpsilon || n <= 0 then
        x0
    else
        findRootIterations (x0 - l * x0Value, l, f, n - 1)

let rec findRootNewton (x0: float, _: float, f: (float -> int -> float), n: int) =
    let x0Value = f x0 0

    if abs x0Value < machineEpsilon || n <= 0 then
        x0
    else
        findRootNewton (x0 - 1.0 / f x0 1 * x0Value, 0.0, f, n - 1)

let f21 x n =
    match n with
    | 0 ->
        Math.Tan x - 1.0 / 3.0 * pown (Math.Tan x) 3 + 1.0 / 5.0 * pown (Math.Tan x) 5
        - 1.0 / 3.0
    | 1 -> 1.0 / pown (Math.Cos x) 2 * (1.0 - pown (Math.Tan x) 2 + pown (Math.Tan x) 4)
    | _ -> failwith "Not implemented"

let ab21 = 0.0, 0.8

let f22 x n =
    match n with
    | 0 -> Math.Acos x - Math.Sqrt(1.0 - 0.3 * pown x 3)
    | 1 ->
        -1.0 / Math.Sqrt(1.0 - pown x 2)
        + 0.45 * pown x 2 / Math.Sqrt(1.0 - 0.3 * pown x 3)
    | _ -> failwith "Not implemented"

let ab22 = 0.0, 1.0

let f23 x n =
    match n with
    | 0 -> 3.0 * x - 4.0 * Math.Log x - 5.0
    | 1 -> 3.0 - 4.0 / x
    | _ -> failwith "Not implemented"

let ab23 = 2.0, 4.0

let maxIterations = 1000

let printTable (xF21B, xF21I, xF21N) (xF22B, xF22I, xF22N) (xF23B, xF23I, xF23N) =
    printfn "_____________________________________________________________________"
    printfn "| Function |     Bisection    |    Iterations    |      Newton      |"
    printfn "|__________|__________________|__________________|__________________|"
    printfn "|   F21    | %16.6f | %16.6f | %16.6f |" xF21B xF21I xF21N
    printfn "|          |                  |                  |                  |"
    printfn "|   F22    | %16.6f | %16.6f | %16.6f |" xF22B xF22I xF22N
    printfn "|          |                  |                  |                  |"
    printfn "|   F23    | %16.6f | %16.6f | %16.6f |" xF23B xF23I xF23N
    printfn "|__________|__________________|__________________|__________________|"

let findRoots _ =
    let xF21 =
        let a, b = ab21
        let x0 = (a + b) / 2.0

        findRootBisection (a, b, f21, maxIterations),
        findRootIterations (x0, 1.0, f21, maxIterations),
        findRootNewton (x0, 0.0, f21, maxIterations)

    let xF22 =
        let a, b = ab22
        let x0 = (a + b) / 2.0

        findRootBisection (a, b, f22, maxIterations),
        findRootIterations (x0, -1.0, f22, maxIterations),
        findRootNewton (x0, 0.0, f22, maxIterations)

    let xF23 =
        let a, b = ab23
        let x0 = (a + b) / 2.0

        findRootBisection (a, b, f23, maxIterations),
        findRootIterations (x0, 1.0, f23, maxIterations),
        findRootNewton (x0, 0.0, f23, maxIterations)

    printTable xF21 xF22 xF23

findRoots ()
