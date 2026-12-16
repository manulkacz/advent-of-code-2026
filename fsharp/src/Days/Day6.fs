namespace MF.AdventOfCode.Days

open MF.Utils

module Day6 =
    let [<Literal>] InteriorNodeDegree = 4

    type NodeId = int
    type Connections = Set<NodeId>

    [<RequireQualifiedAccess>]
    module Parser =
        let parseLines (input: string list) =
            let tryParseLine line =
                match line |> String.split "-" with
                | [node; numbers] ->
                    let nodeNumbers = numbers |> String.split "," |> List.map int
                    Some (int node, nodeNumbers)
                | _ -> None

            input |> List.choose tryParseLine

    type AdjacencyMap = Map<NodeId, Connections>

    [<RequireQualifiedAccess>]
    module AdjacencyMap =
        let create input : AdjacencyMap =
            let expandConnections (node, connections) =
                let reverseConnections = connections |> List.map (fun n -> n, [node])
                (node, connections) :: reverseConnections

            input
            |> Parser.parseLines
            |> List.collect expandConnections
            |> List.groupBy fst
            |> List.map (fun (node, connections) -> 
                node, connections |> List.collect snd |> Set.ofList
            )
            |> Map.ofList

    [<RequireQualifiedAccess>]
    module Task1 =
        let private reduceMap map : AdjacencyMap =
            map
            |> Map.filter (fun _ connections -> connections |> Set.count = InteriorNodeDegree)
            |> fun interiorNodes ->
                interiorNodes
                |> Map.map (fun _ connections ->
                    connections |> Set.filter (fun n -> interiorNodes |> Map.containsKey n)
                )

        let rec private findCenterNode map =
            match map |> Map.count with
            | 0 -> failwith "No center node found"
            | 1 -> map |> Map.toSeq |> Seq.exactlyOne |> fst
            | _ -> map |> reduceMap |> findCenterNode

        // 7-8              4--9--2
        // 6-9,8            |  |  |
        // 1-4,6            1--6--5
        // 5-7,6,2          |  |  |
        // 9-2,4            3--8--7
        // 3-1
        // 8-3
        let run (input: string list) =
            input
            |> AdjacencyMap.create
            |> findCenterNode

    [<RequireQualifiedAccess>]
    module Task2 =
        open Feather.ErrorHandling

        [<RequireQualifiedAccess>]
        type Coordinates = int * int
        type NodeId = int
        type OppositePair = NodeId * NodeId
        type CoordinateMap = Map<NodeId, Coordinates>

        [<RequireQualifiedAccess>]
        type Direction =
            | Top
            | Bottom
            | Left
            | Right

        [<RequireQualifiedAccess>]
        module Direction =
            let toCoordinates (x, y) direction : Coordinates =
                match direction with
                | Direction.Top -> x, y + 1
                | Direction.Bottom -> x, y - 1
                | Direction.Left -> x - 1, y
                | Direction.Right -> x + 1, y

            let fromCoordinates (originX, originY) (targetX, targetY) =
                match targetX - originX, targetY - originY with
                | 0, 1 -> Some Direction.Top
                | 0, -1 -> Some Direction.Bottom
                | -1, 0 -> Some Direction.Left
                | 1, 0 -> Some Direction.Right
                | _ -> None

            let opposite = function
                | Direction.Top -> Direction.Bottom
                | Direction.Bottom -> Direction.Top
                | Direction.Left -> Direction.Right
                | Direction.Right -> Direction.Left

        [<RequireQualifiedAccess>]
        module Node =
            let private findOppositePairs (map: AdjacencyMap) (connections: Connections) : OppositePair list =
                Seq.allPairs connections connections
                |> Seq.filter (fun (a, b) -> a < b)
                |> Seq.filter (fun (a, b) ->
                    let connectionsA = map |> Map.find a
                    let connectionsB = map |> Map.find b
                    Set.intersect connectionsA connectionsB
                    |> Set.count
                    |> (=) 1
                )
                |> Seq.toList

            let (|Interior|Boundary|Corner|) (nodeId, adjacencyMap) =
                let connections = adjacencyMap |> Map.find nodeId

                match connections |> findOppositePairs adjacencyMap with
                | [pairA; pairB] -> Interior (pairA, pairB)
                | [a, b] ->
                    let remainingNode = Set.difference connections (set [a; b]) |> Seq.exactlyOne
                    Boundary ((a, b), remainingNode)
                | [] ->
                    match connections |> Set.toList with
                    | [a; b] -> Corner (a, b)
                    | _ -> failwith "Expected exactly two connections"
                | _ -> failwith "Unexpected number of opposite pairs."

        [<RequireQualifiedAccess>]
        type PositionedNode = {
            NodeId: NodeId
            Direction: Direction
        }

        [<RequireQualifiedAccess>]
        module PositionedNode =
            let create nodeId direction =
                {
                    PositionedNode.NodeId = nodeId
                    PositionedNode.Direction = direction |> Option.defaultWith (fun () ->
                        failwithf "Cannot resolve direction for node %d" nodeId
                    )
                }

        let private node1TargetCoords = 47,30
        let private node2TargetCoords = 29,59
        let private node3TargetCoords = 56,35

        type Transformation = Coordinates -> Coordinates

        module Transformation =
            let rotate90 (x, y) = y, -x
            let rotate180 = rotate90 >> rotate90
            let rotate270 = rotate180 >> rotate90
            let mirrorX (x, y) = x, -y
            let translate (offsetX, offsetY) (x, y) =
                x + offsetX, y + offsetY

            let transformations =
                [
                    id
                    rotate90
                    rotate180
                    rotate270
                    mirrorX
                    mirrorX >> rotate90
                    mirrorX >> rotate180
                    mirrorX >> rotate270
                ]
                |> List.map (fun f -> f >> translate node1TargetCoords)

        module CoordinateMap =
            let private createDirectionResolver (adjacencyMap: AdjacencyMap) (coordinateMap: CoordinateMap) mainNode =
                let tryGetKnownDirection referenceNode node =
                    match coordinateMap |> Map.tryFind referenceNode, coordinateMap |> Map.tryFind node with
                    | Some origin, Some target -> Direction.fromCoordinates origin target
                    | _ -> None

                let tryResolveViaCommonNode referenceNode node=
                    let commonNode =
                        Set.intersect adjacencyMap[referenceNode] adjacencyMap[node]
                        |> Set.remove mainNode
                        |> Seq.exactlyOne

                    tryGetKnownDirection referenceNode commonNode

                let tryResolveDirection node (referenceNodes: NodeId list) (oppositeNode: NodeId option)  =
                    tryGetKnownDirection mainNode node
                    |> Option.orElseWith (fun () ->
                        referenceNodes |> List.tryPick (fun referenceNode ->
                            tryResolveViaCommonNode referenceNode node
                        )
                    )
                    |> Option.orElseWith (fun () ->
                        oppositeNode |> Option.bind (tryGetKnownDirection mainNode) |> Option.map Direction.opposite
                    )

                tryResolveDirection

            let private resolveNodePositions (adjacencyMap: AdjacencyMap) (coordinateMap: CoordinateMap) mainNode: PositionedNode list =
                let tryResolveDirection= createDirectionResolver adjacencyMap coordinateMap mainNode
                let isInitial = coordinateMap |> Map.count = 1

                match mainNode, adjacencyMap with
                | Node.Interior ((a, b), (c, d)) when isInitial ->
                    [
                        PositionedNode.create a (Some Direction.Top)
                        PositionedNode.create b (Some Direction.Bottom)
                        PositionedNode.create c (Some Direction.Left)
                        PositionedNode.create d (Some Direction.Right)
                    ]
                | Node.Interior ((a, b), (c, d)) ->
                    let directionA = tryResolveDirection a [c; d] (Some b)
                    let directionB = directionA |> Option.map Direction.opposite
                    let directionC = tryResolveDirection c [a; b] (Some d)
                    let directionD = directionC |> Option.map Direction.opposite

                    [
                        PositionedNode.create a directionA
                        PositionedNode.create b directionB
                        PositionedNode.create c directionC
                        PositionedNode.create d directionD
                    ]                
                | Node.Boundary ((a, b), remainingNode) when isInitial ->
                    [
                        PositionedNode.create a (Some Direction.Top)
                        PositionedNode.create b (Some Direction.Bottom)
                        PositionedNode.create remainingNode (Some Direction.Left)
                    ]
                | Node.Boundary ((a, b), remainingNode) ->
                    let directionA = tryResolveDirection a [remainingNode] (Some b)
                    let directionB = directionA |> Option.map Direction.opposite
                    let directionRemainingNode = tryResolveDirection remainingNode [a; b] None

                    [
                        PositionedNode.create a directionA
                        PositionedNode.create b directionB
                        PositionedNode.create remainingNode directionRemainingNode
                    ]
                | Node.Corner (a, b) when isInitial ->
                    [
                        PositionedNode.create a (Some Direction.Top)
                        PositionedNode.create b (Some Direction.Left)
                    ]
                | Node.Corner (a, b) ->
                    let directionA = tryResolveDirection a [b] None
                    let directionB = tryResolveDirection b [a] None

                    [
                        PositionedNode.create a directionA
                        PositionedNode.create b directionB
                    ]

            let rec private resolveCoordinates nodeId (adjacencyMap: AdjacencyMap) (coordinateMap: CoordinateMap) =
                let connections = adjacencyMap |> Map.find nodeId

                if connections |> Set.forall coordinateMap.ContainsKey then coordinateMap
                else
                    let coordinateMap =
                        resolveNodePositions adjacencyMap coordinateMap nodeId
                        |> List.fold (fun coordinateMap positionedNode ->
                            let nodeCoordinates = positionedNode.Direction |> Direction.toCoordinates (coordinateMap |> Map.find nodeId)
                            coordinateMap |> Map.add positionedNode.NodeId nodeCoordinates
                        ) coordinateMap

                    connections |> Set.fold (fun coordinateMap nodeId ->
                        coordinateMap |> resolveCoordinates nodeId adjacencyMap
                    ) coordinateMap

            let create (map: AdjacencyMap) : CoordinateMap =
                let initialNode = 1

                Map.empty
                |> Map.add initialNode (0,0)
                |> resolveCoordinates initialNode map

        let findRightTransformation (coordinateMap: CoordinateMap) =
            Transformation.transformations
            |> List.tryFind (fun transformationF ->
                let node2Coords = transformationF coordinateMap[2]
                let node3Coords = transformationF coordinateMap[3]

                node2Coords = node2TargetCoords && node3Coords = node3TargetCoords
            )

        let findNodeCoordinates nodeId (coordinateMap: CoordinateMap) = maybe {
            let! transformationF = coordinateMap |> findRightTransformation
            return transformationF coordinateMap[nodeId]
        }

        // Y/X   10 11 12       first map with coordinates, before rotating/mirroring
        // 22    2--5--7        7--8--3
        //       |  |  |        |  |  |
        // 21    9--6--8        5--6--1
        //       |  |  |        |  |  |
        // 20    4--1--3        2--9--4
        let run (input: string list) =
            input
            |> AdjacencyMap.create
            |> CoordinateMap.create
            |> findNodeCoordinates 2026
            |> Option.get
            |> string
