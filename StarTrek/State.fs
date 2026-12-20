module State

open Domain
open Sector
open Quadrant
open Enterprise
open System

type Galaxy = {
    Quadrants : Quadrant array2d 
    }

type State = {
    Galaxy : Galaxy
    Enterprise : Enterprise
    StarDate : double              // T
    NumberOfStarDays : int      // T9
    StartedOnStardate : double     // T0
    DamageRepairDelay : double     // D4
    CurrentQuadrant : QuadrantId
    CurrentSector : SectorId
    InitialKlingons : int          // K7
    TotalKlingons : int
    TotalStarbases : int
    TotalStars : int    
    DirectionArray : int array2d
    EndOfGameReason : Endings option
    }

let currentQuadrant state = state.Galaxy.Quadrants.[fst state.CurrentQuadrant, snd state.CurrentQuadrant]

let ensureAtLeastOneStarbase state quadrantId =
    if state.TotalStarbases > 0 then
        state
    else
        let quadrant = state.Galaxy.Quadrants[fst quadrantId, snd quadrantId]
        let extraKlingons = if quadrant.Klingons < 2 then 1 else 0

        state.Galaxy.Quadrants[fst quadrantId, snd quadrantId] <-
            { quadrant with
                Starbases = quadrant.Starbases + 1
                Klingons = quadrant.Klingons + extraKlingons }

        { state with
            TotalStarbases = state.TotalStarbases + 1
            TotalKlingons = state.TotalKlingons + extraKlingons
            InitialKlingons = state.InitialKlingons + extraKlingons }

let createState (random: Random) =
    let createGalaxy =
        { Quadrants = Array2D.init maxQuadrants maxQuadrants (fun i j -> createQuadrant random i j) }

    let arrayOfMove = [|
        [| 0; 1|]
        [| -1; 1|]
        [| -1; 0|]
        [| -1; -1|]
        [| 0; -1|]
        [| 1; -1|]
        [| 1; 0|]
        [| 1; 1|]
        [| 0; 1|]
        |]

    let tmpStarDate = (random.NextDouble() * 20.0 + 20.0) * 100.0

    let s = {
        Galaxy = createGalaxy
        Enterprise = createEnterprise (0,0) 
        StarDate = tmpStarDate
        StartedOnStardate = tmpStarDate
        NumberOfStarDays = 25 + (int) (random.NextDouble() * 10.0)
        DamageRepairDelay = 0.5 * random.NextDouble()
        CurrentQuadrant = QuadrantId(0, 0)
        CurrentSector = SectorId(0,0)
        InitialKlingons = 0
        TotalKlingons = 0
        TotalStarbases = 0
        TotalStars = 0
        DirectionArray = Array2D.init 9 2 (fun i j -> arrayOfMove[i][j])
        EndOfGameReason = None
        }

    let mutable totalStarbases = 0
    let mutable totalKlingons = 0
    let mutable totalStars = 0

    s.Galaxy.Quadrants |> Array2D.iteri (fun i j quadrant ->
            totalStarbases <- totalStarbases + quadrant.Starbases
            totalKlingons <- totalKlingons + quadrant.Klingons
            totalStars <- totalStars + quadrant.Stars
        )

    { s with
        InitialKlingons = totalKlingons
        TotalKlingons = totalKlingons
        TotalStarbases = totalStarbases
        TotalStars = totalStars }


let getKlingons state =
    let mutable klingons = []
    let quadrant = currentQuadrant state

    quadrant.Sectors |> Array2D.iteri (fun i j sector ->
            match sector with
            | Klingon k -> klingons <- k :: klingons
            | _ -> ()
        )

    klingons

let getStarbases state = 
    let mutable starbases = []
    let quadrant = currentQuadrant state

    quadrant.Sectors |> Array2D.iteri (fun i j sector ->
            match sector with
            | Starbase s -> starbases <- s :: starbases
            | _ -> ()
        )

    starbases

