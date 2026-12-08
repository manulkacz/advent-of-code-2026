namespace MF.AdventOfCode.Days

open System
open Feather.ErrorHandling
open MF.Utils

module Day5 =
    let [<Literal>] LeftBorder = '['
    let [<Literal>] RightBorder = ']'
    let [<Literal>] Space = " "
    let [<Literal>] Multiply = "*"
    let [<Literal>] Division = "/"
    let [<Literal>] Replace = "->"
    let [<Literal>] Backspace = "bksp"
    let [<Literal>] Oct = "oct"
    
    [<RequireQualifiedAccess>]
    type private Button =
        | Append of string
        | Multiply of int
        | Division of int
        | Replace of oldOne: string * newOne: string
        | Backspace
        | Oct

    [<RequireQualifiedAccess>]
    module private Button =
        let tryParse (raw: string) =
            let trimmedText = raw.Trim([|LeftBorder; RightBorder|])
            let text = trimmedText.Replace(Space, "")

            let isDigits (value: string) =
                value.Length > 0 && value |> Seq.forall (fun c -> c >= '0' && c <= '9')
            
            match text with
            | Backspace -> Some Button.Backspace
            | Oct -> Some Button.Oct
            | s when s.StartsWith(Multiply) ->
                s.Substring(1) 
                |> Int.tryParse
                |> Option.map Button.Multiply
            | s when s.StartsWith(Division) ->
                s.Substring(1)
                |> Int.tryParse
                |> Option.filter ((<>) 0)
                |> Option.map Button.Division
            | s ->
                match s |> String.split Replace with
                | [oldOne; newOne] when oldOne |> isDigits && newOne |> isDigits ->
                    Some (Button.Replace (oldOne, newOne))
                | [s] when s |> isDigits -> Some (Button.Append s)
                | _ -> None

        let private append (b: string) (a: int) = string a + b |> int
        let private multiply a b : int  = a * b
        let private divide b a : int = a / b
        let private backspace number : int = number / 10

        let private replace (oldString: string) (newString: string) (value: int) =
            let stringValue = value |> string
            stringValue.Replace (oldString, newString) |> int

        let private oct number : int =
            let rec fold acc n =
                let divisionResult = n / 8
                let finalAcc = n % 8 :: acc

                if divisionResult = 0 then finalAcc else fold finalAcc divisionResult

            fold [] number |> List.map string |> String.concat "" |> int
        
        let push = function
            | Button.Append s -> append s
            | Button.Multiply multiplier -> multiply multiplier
            | Button.Division divider -> divide divider
            | Button.Replace (oldOne, newOne) -> replace oldOne newOne
            | Button.Backspace -> backspace
            | Button.Oct -> oct

    [<RequireQualifiedAccess>]
    module private Buttons =
        let tryParse = function
            | [] -> None
            | line :: _ ->
                let tokens = line |> String.split Space
                let collect (parsedButtons: Button list option) token = maybe {
                    let! button = token |> Button.tryParse
                    let! buttons = parsedButtons
                    return button :: buttons
                }

                tokens
                |> List.fold collect (Some [])
                |> Option.map List.rev

    let private pushButtons (displayedValue: int -> int -> int) buttons initial =
        let folder (final: Set<int>) button =
            initial
            |> Set.fold (fun acc current ->
                let result = Button.push button current
                Set.add (result |> displayedValue current) acc
            ) final

        buttons |> List.fold folder (set [])

    // [1->9] [*5] [/3]
    let task1 (input: string list) = maybe {
        let initialValues = set [0]
        let! buttons = input |> Buttons.tryParse
        let nextValues = pushButtons (fun _ r -> r) buttons

        return [1..3]
        |> List.fold (fun (initial, final) _ ->
            let countedValues = nextValues initial
            countedValues, final |> Set.union countedValues
        ) (initialValues, initialValues)
        |> snd
        |> Seq.sum
    }

    let task2 (input: string list) = maybe {
        let initialValues = set [0]
        let! buttons = input |> Buttons.tryParse
        let fourDigitDisplay = fun originValue result -> if result > 9999 then originValue else result
        let nextValues = pushButtons fourDigitDisplay buttons

        let rec loop initial final =
            let countedValues = nextValues initial
            let newValues = Set.difference countedValues final

            if newValues |> Set.isEmpty
                then final
            else
                loop newValues (final |> Set.union newValues)

        return loop initialValues initialValues |> Seq.sum
    }
