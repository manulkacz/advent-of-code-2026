namespace MF.AdventOfCode.Days

module Day4 =
    let [<Literal>] Joker = '?'

    let private instructionLength (printCode: string) =
        let indexedPrintCode =
            printCode
            |> Seq.indexed
            |> Seq.filter (fun (_, c) -> c <> Joker)
            |> Seq.toList

        let isInstructionLengthValid lengthCandidate =
            indexedPrintCode
            |> List.groupBy (fun (i, _) -> i % lengthCandidate)
            |> List.map (fun (_, charsByIndex) ->
                let chars = charsByIndex |> List.distinctBy snd
                lengthCandidate, chars
            )
            |> List.forall (fun (_, chars) -> chars |> List.length <= 1)

        seq { 1 .. printCode.Length } |> Seq.find isInstructionLengthValid

    // rgbrgbrgbr
    // ?rv
    // o??v???y
    // ??bg?v??
    // ??b?????
    // ???
    let task1 (input: string list) =
        input |> List.sumBy instructionLength

    let task2 (input: string list) =
        input
        |> String.concat ""
        |> instructionLength
