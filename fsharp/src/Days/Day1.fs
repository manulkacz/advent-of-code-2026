namespace MF.AdventOfCode.Days

[<RequireQualifiedAccess>]
module Day1 =
    let private productOfRankedIds order count input =
        input
        |> List.map int
        |> List.countBy id
        |> order
        |> List.truncate count
        |> List.map fst
        |> List.fold ( * ) 1

    let task1 (input: string list) =
        productOfRankedIds (List.sortByDescending snd) 3 input

    let task2 (input: string list) =
        productOfRankedIds (List.sortBy snd) 3 input
