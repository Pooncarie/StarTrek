module Menu

open State
open Input

type Menu = 
    {
      Command : string
      Text : string
      Function: State -> State
      Exit: bool
    }

let inputValidMenuOption (prompt : string) commands =
    let commandNames = commands |> List.map (fun menuItem -> menuItem.Command)

    let printOptions () =
        printfn "   "
        printfn "ENTER ONE OF THE FOLLOWING:"
        commands |> List.iter (fun menuItem -> printfn $"{menuItem.Command} - {menuItem.Text}")
        printfn "   "

    let rec readCommand () =
        printf "%s" prompt

        match getStringInRange readLine commandNames with
        | Some command ->
            commands |> List.find (fun menuItem -> menuItem.Command = command)
        | None ->
            printOptions ()
            readCommand ()

    readCommand ()
