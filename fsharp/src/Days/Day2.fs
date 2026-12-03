namespace MF.AdventOfCode.Days

open System

module Day2 =
    let [<Literal>] Waypoints = "roygbv"
    let [<Literal>] InitialStep = 'r'

    let private generateWay programLength =
        String.replicate programLength Waypoints + string InitialStep

    let private robotSteps instructions =
        let way = generateWay (String.length instructions)
        let step (totalSteps: int) (color: char) =
            way.IndexOf(color, totalSteps + 1)

        instructions |> Seq.fold step 0

    // Starting at a red waypoint, what distance would the program cause the robot to travel?
    let task1 (input: string list) =
        input
        |> List.head
        |> robotSteps

    // Starting at a red waypoint, what distance would the rearranged program cause the robot to travel?
    let task2 (input: string list) =
        let waypointOrder point =
            if point = InitialStep then Waypoints.Length else Waypoints.IndexOf(point)

        input
        |> List.head
        |> Seq.sortByDescending waypointOrder
        |> String.Concat
        |> robotSteps
