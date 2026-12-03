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

    // Analyze your list of IDs. What do you get if you multiply together the three IDs
    // which appear most often?
    let task1 (input: string list) =
        productOfRankedIds (List.sortByDescending snd) 3 input

    // Analyze your list of IDs. What do you get if you multiply together the three IDs
    // which appear least often?
    let task2 (input: string list) =
        productOfRankedIds (List.sortBy snd) 3 input
