module Menu2

open Input
open State

type Menu2 = {
    Key : string
    Text : string
    Function: State -> string list
    Exit : bool
    }

let inputValidMenuOption2 (prompt : string) commands =
    let validKeys = commands |> List.map (fun menuItem -> menuItem.Key)

    let printOptions () =
        printfn "   "
        printfn "ENTER ONE OF THE FOLLOWING:"
        commands |> List.iter (fun menuItem -> printfn $"{menuItem.Key} - {menuItem.Text}")
        printfn "   "

    let rec readCommand () =
        printf "%s" prompt

        match getStringInRange readLine validKeys with
        | Some key ->
            commands |> List.find (fun menuItem -> menuItem.Key = key)
        | None ->
            printOptions ()
            readCommand ()

    readCommand ()
