// Вариант 21

type 't simpleList =
    | Nil
    | (::) of 't * 't simpleList

let getEmpty = Nil

let isEmpty =
    function
    | Nil -> true
    | _ :: _ -> false

let getHead =
    function
    | Nil -> failwith "List is empty"
    | head :: _ -> head

let getTail =
    function
    | Nil -> failwith "List is empty"
    | _ :: tail -> tail

let rec append l x =
    match l with
    | Nil -> x :: Nil
    | head :: tail -> head :: append tail x

let rec getItem l i =
    match l with
    | Nil -> failwith "Out of range"
    | head :: tail -> if i = 0 then head else getItem tail (i - 1)

let rec setItem l i x =
    match l with
    | Nil -> failwith "Out of range"
    | head :: tail -> if i = 0 then x :: tail else head :: setItem tail (i - 1) x

let rec delItem l i =
    match l with
    | Nil -> failwith "Out of range"
    | head :: tail -> if i = 0 then tail else head :: delItem tail (i - 1)

let rec cycleFor f state iter i =
    let next = iter i

    if next = i then state else cycleFor f (f state i) iter next

let makeIter f stop = fun i -> if i >= stop then i else f i

let rec cycleWhile f state cond =
    if not (cond state) then
        state
    else
        cycleWhile f (f state) cond

let abs (x: float) = if x < 0.0 then -x else x

let fact x =
    let rec calculateFact x acc =
        if x <= 1 then acc else calculateFact (x - 1) (acc * x)

    calculateFact x 1

let distribution (start: float) (stop: float) (count: int) =
    let len: float = stop - start
    let chunk: float = len / float count

    cycleFor (fun l i -> append l (start + float i * chunk)) getEmpty (makeIter ((+) 1) count) 0

let targetFunction x : float =
    (pown x 2 / 4.0 + x / 2.0 + 1.0) * exp (x / 2.0)

let simpleSeriesMember (n: int) (x: float) =
    float (pown n 2 + 1) * pown (x / 2.0) n / float (fact n)

let smartSeriesMember (lastPartOne: int) (lastPartTwo: float) (n: int) (x: float) =
    let nextPartOne = lastPartOne + 2 * (n - 1) + 1
    let nextPartTwo = lastPartTwo * (x / 2.0) / float (n)

    float nextPartOne * nextPartTwo, nextPartOne, nextPartTwo

let eps = float (pown 10.0 -9)

let startPoint = 0.1
let endPoint = 0.6
let pointsCount = 10

let getFunctionValueSimple x =
    let s, n, _ =
        cycleWhile
            (fun (s: float, n: int, l: float) ->
                let next = simpleSeriesMember n x

                s + next, n + 1, next

            )
            (0, 0, eps)
            (fun (_, _, l) -> abs l >= eps)

    s, n

let getFunctionValueSmart x =
    let s, n, _, _, _ =
        cycleWhile
            (fun (s: float, n: int, _, l1: int, l2: float) ->
                let next, next1, next2 = smartSeriesMember l1 l2 n x

                s + next, n + 1, next, next1, next2

            )
            (1, 1, eps, 1, 1)
            (fun (_, _, l, _, _) -> abs l >= eps)

    s, n

let printTable points builtin simpleTaylor simpleN smartTaylor smartN size =
    let getValues (points, builtin, simpleTaylor, simpleN, smartTaylor, smartN) (i: int) =
        getItem points i,
        getItem builtin i,
        getItem simpleTaylor i,
        getItem simpleN i,
        getItem smartTaylor i,
        getItem smartN i

    printfn "__________________________________________________________________"
    printfn "|   x   | Builtin | Simple Taylor |   N   | Smart Taylor |   N   |"
    printfn "|_______|_________|_______________|_______|______________|_______|"

    cycleFor
        (fun state i ->
            let a, b, c, d, e, f = getValues state i

            printfn "| %5.2f | %7.4f | %13.4f | %5d | %12.4f | %5d |" a b c d e f
            state

        )
        (points, builtin, simpleTaylor, simpleN, smartTaylor, smartN)
        (makeIter ((+) 1) size)
        0
    |> ignore

    printfn "|_______|_________|_______________|_______|______________|_______|"

let researchFunction _ =
    let points = append (distribution startPoint endPoint (pointsCount - 1)) endPoint

    let builtin, simpleTaylor, simpleN, smartTaylor, smartN =
        cycleFor
            (fun (builtin, simpleTaylor, simpleN, smartTaylor, smartN) i ->
                let x = getItem points i
                let smpl, smplN = getFunctionValueSimple x
                let smrt, smrtN = getFunctionValueSmart x

                append builtin (targetFunction x),
                append simpleTaylor smpl,
                append simpleN smplN,
                append smartTaylor smrt,
                append smartN smrtN

            )
            (getEmpty, getEmpty, getEmpty, getEmpty, getEmpty)
            (makeIter ((+) 1) pointsCount)
            0

    printTable points builtin simpleTaylor simpleN smartTaylor smartN pointsCount

researchFunction ()
