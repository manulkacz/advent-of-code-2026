namespace MF.AdventOfCode.Days

module Day3 =
    let [<Literal>] Tree = '#'

    let private findTrees (index, char) =
        if char = Tree then Some index else None

    // #...#
    // .....
    // .....
    // .....
    // #...#
    let task1 (input: string list) =
        let folder squaresCount (rowIndex, row) =
            let treeIndices =
                row
                |> Seq.indexed
                |> Seq.choose findTrees
                |> Seq.toList

            let rec countSquaresInRow remaining =
                match remaining with
                | [] | [_] -> 0
                | leftCorner :: rest ->
                    let firstCount =
                        rest
                        |> List.sumBy (fun rightCorner ->
                            let lowerRowIndex = rowIndex + (rightCorner - leftCorner)
                            if lowerRowIndex >= input.Length then 0
                            else
                                let lowerRow = input.[lowerRowIndex]
                                if lowerRow.[leftCorner] = Tree && lowerRow.[rightCorner] = Tree then 1
                                else 0
                        )
                    firstCount + countSquaresInRow rest

            squaresCount + countSquaresInRow treeIndices
        
        input
        |> List.indexed
        |> List.fold folder 0

    let task1Solution2 (input: string list) =
        let folder totalSquaresCount (rowIndex, row) =
            let countSquaresByRow (count, leftCorners) rightCorner =
                let squaresCount = leftCorners |> List.sumBy (fun leftCorner ->
                    let lowerRowIndex = rowIndex + (rightCorner - leftCorner)
                    if lowerRowIndex >= input.Length then 0
                    else
                        let lowerRow = input.[lowerRowIndex]
                        if lowerRow.[rightCorner] = Tree && lowerRow.[leftCorner] = Tree then 1
                        else 0
                )
                count + squaresCount, rightCorner :: leftCorners

            let squaresCountByRow =
                row
                |> Seq.indexed
                |> Seq.choose findTrees
                |> Seq.fold countSquaresByRow (0, [])
                |> fst

            totalSquaresCount + squaresCountByRow
        
        input
        |> List.indexed
        |> List.fold folder 0

    // .#.........#...#
    // ....#...........
    // ................
    // #...............
    // ...#.......#...#
    let task2 (input: string list) =
        let folder totalSquaresCount (rowIndex, row) =
            let countSquaresByRow (count, rightCorners) leftCorner =
                let leftTopCornerRow = fst leftCorner
                let leftTopCornerCol = snd leftCorner
                let lowerRightCandidates = 
                    [leftTopCornerRow + 1 .. input.Length - 1]
                    |> List.collect (fun r ->
                        let row = input.[r]
                        [leftTopCornerCol + 1 .. row.Length - 1]
                        |> List.choose (fun c -> if row.[c] = Tree then Some (r, c) else None)
                    )

                let squaresCount = rightCorners @ lowerRightCandidates |> List.sumBy (fun rightCorner ->
                    let rightTopCornerRow = fst rightCorner
                    let rightTopCornerCol = snd rightCorner

                    let rowDelta = rightTopCornerRow - leftTopCornerRow
                    let columnDelta = rightTopCornerCol - leftTopCornerCol

                    let rightBottomCornerRowIndex = rightTopCornerRow + columnDelta

                    if rightBottomCornerRowIndex >= input.Length then 0
                    else
                        let rightBottomCornerRow = input.[rightBottomCornerRowIndex]
                        let rightBottomCornerCol = rightTopCornerCol - rowDelta
                        let leftBottomCornerRow = input.[rightBottomCornerRowIndex - rowDelta]
                        let leftBottomCornerCol = rightBottomCornerCol - columnDelta

                        if leftBottomCornerCol < 0 then 0
                        else
                            if rightBottomCornerRow.[rightBottomCornerCol] = Tree && leftBottomCornerRow.[leftBottomCornerCol] = Tree then 1
                            else 0
                )
                count + squaresCount, leftCorner :: rightCorners

            let squaresCountByRow =
                row
                |> Seq.indexed
                |> Seq.choose findTrees
                |> Seq.map (fun i -> rowIndex, i)
                |> Seq.rev
                |> Seq.fold countSquaresByRow (0, [])
                |> fst

            totalSquaresCount + squaresCountByRow
        
        input
        |> List.indexed
        |> List.fold folder 0
