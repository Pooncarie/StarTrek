module Input

open System
open Domain

let readLine() : string =
    match Console.ReadLine() with
    | null -> raise (System.IO.EndOfStreamException("No more input is available."))
    | line -> line.Trim().ToUpper()

let private getInteger (lineReader: unit -> string) : int option =
    match Int32.TryParse(lineReader()) with
    | true, value -> Some value
    | false, _ -> None

let private getDouble (lineReader: unit -> string) : double option =
    match Double.TryParse(lineReader()) with
    | true, value -> Some value
    | false, _ -> None

let private getDoubleInRange (lineReader: unit -> string) range : double option =
    match Double.TryParse(lineReader()) with
    | true, value when range |> List.contains value -> Some value
    | _ -> None

let getStringInRange (lineReader: unit -> string)  range : string option =
    let str = lineReader()
    if range |> List.exists(fun x -> x = str) then
        Some str
    else
        None

let private inputUntilValid (prompt : string) (errorMessage : string) (parse : unit -> 'T option) =
    let rec loop () =
        printf "%s" prompt

        match parse () with
        | Some value -> value
        | None ->
            printfn "%s" errorMessage
            loop ()

    loop ()

let inputInteger (prompt : string) =
    inputUntilValid prompt "!NUMBER EXPECTED - RETRY INPUT LINE" (fun () -> getInteger readLine)

let inputDouble (prompt : string) =
    inputUntilValid prompt "!NUMBER EXPECTED - RETRY INPUT LINE" (fun () -> getDouble readLine)

let inputDoubleInRange (prompt : string) range =
    let errorMessage =
        $"!NUMBER IN {range |> List.min} - {range |> List.max} EXPECTED - RETRY INPUT LINE"

    inputUntilValid prompt errorMessage (fun () -> getDoubleInRange readLine range)

let inputString (prompt : string) =
    printf "%s" prompt
    readLine()



let inputCoordinate (prompt : string) =
    printf "%s" prompt
    let str = readLine()
    let bits = str.Split(',')

    if bits.Length <> 2 then
        None
    else
        let x = bits.[0].Trim()
        let y = bits.[1].Trim()

        match Double.TryParse(x), Double.TryParse(y) with
        | (true, numX), (true, numY)
            when sectorRange |> List.contains(int numX - 1)
                 && sectorRange |> List.contains(int numY - 1) ->
            Some(numX, numY)
        | _ -> None
