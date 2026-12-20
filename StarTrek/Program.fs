(*
10 REM SUPER STARTREK - MAY 16,1978 - REQUIRES 24K MEMORY
30 REM
40 REM ****        **** STAR TREK ****        ****
50 REM **** SIMULATION OF A MISSION OF THE STARSHIP ENTERPRISE,
60 REM **** AS SEEN ON THE STAR TREK TV SHOW.
70 REM **** ORIGIONAL PROGRAM BY MIKE MAYFIELD, MODIFIED VERSION
80 REM **** PUBLISHED IN DEC'S "101 BASIC GAMES", BY DAVE AHL.
90 REM **** MODIFICATIONS TO THE LATTER (PLUS DEBUGGING) BY BOB
100 REM *** LEEDOM - APRIL & DECEMBER 1974,
110 REM *** WITH A LITTLE HELP FROM HIS FRIENDS . . .
120 REM *** COMMENTS, EPITHETS, AND SUGGESTIONS SOLICITED --
130 REM *** SEND TO:  R. C. LEEDOM
140 REM ***           WESTINGHOUSE DEFENSE & ELECTRONICS SYSTEMS CNTR.
150 REM ***           BOX 746, M.S. 338
160 REM ***           BALTIMORE, MD  21203
170 REM ***
180 REM *** CONVERTED TO MICROSOFT 8 K BASIC 3/16/78 BY JOHN GORDERS
190 REM *** LINE NUMBERS FROM VERSION STREK7 OF 1/12/75 PRESERVED AS
200 REM *** MUCH AS POSSIBLE WHILE USING MULTIPLE STATEMENTS PER LINE
205 REM *** SOME LINES ARE LONGER THAN 72 CHARACTERS; THIS WAS DONE
210 REM *** BY USING "?" INSTEAD OF "PRINT" WHEN ENTERING LINES
215 REM ***
*)

(*
    This is a port of the original Star Trek game written in BASIC to F#.
    This is a list of variables in the BASIC version.

     B9 -> Total Starbases
     K9 -> Total Klingon Ships
     E -> Total Energy
     E0 -> Initial Energy
     P -> Total Photon Torpedoes
     P0 -> Initial Photon Torpedoes
     T -> State.StarDate
     T9 -> State.TotalStarDate
     T0 -> State.CurrentStarDate
     N -> warpFactor
     D() -> Device Array
     K() -> Klingon array, each element is a tuple of (x, y, strength) in current Quadrant
     Q1 & Q2 -> Current quadrant
     S1 & S2 -> Current sector
*)

open System
open Domain
open Enterprise
open Klingon
open Sector
open Quadrant
open State
open QuadrantNames
open Input
open Menu

let printList (list: string list) =
    list |> List.iter (fun line -> printfn "%s" line)


let getEfficiencyRating state =
    let elapsedStardates = state.StarDate - state.StartedOnStardate
    let ratio = double state.InitialKlingons / elapsedStardates
    1000.0 * ratio * ratio

let getEndOfGameText state =
    let starDate = $"IT IS STARDATE {state.StarDate}."

    match state.EndOfGameReason with
    | Some Destroyed ->
        [ starDate
          "THE ENTERPRISE HAS BEEN DESTROYED. THEN FEDERATION "
          "WILL BE CONQUERED" ]
    | Some Won ->
        [ starDate
          "CONGRATULATIONS, CAPTAIN! THE LAST KLINGON BATTLE CRUISER"
          "MENACING THE FEDERATION HAS BEEN DESTROYED."
          ""
          $"YOUR EFFICIENCY RATING IS {getEfficiencyRating state}." ]
    | Some Quit ->
        [ starDate
          $"THERE WERE {state.TotalKlingons} KLINGON BATTLE CRUISERS LEFT AT"
          "THE END OF YOUR MISSION." ]
    | Some TooLong ->
        [ starDate
          "YOU HAVE EXCEEDED YOUR ALLOWED DAYS"
          "THE FEDERATION WILL BE CONQUERED." ]
    | Some NoEnergy ->
        [ starDate
          "YOU DO NOT HAVE THE ENERGY TO COMBAT THE KLINGONS."
          "THE FEDERATION WILL BE CONQUERED." ]
    | Some FatalError ->
        [ starDate
          " ** FATAL ERROR **   YOU'VE JUST STRANDED YOUR SHIP IN SPACE"
          "YOU HAVE INSUFFICIENT MANEUVERING ENERGY, AND SHIELD CONTROL"
          "IS PRESENTLY INCAPABLE OF CROSS-CIRCUITING TO ENGINE ROOM!!" ]
    | None -> []

let endOfGame state =
    printList (getEndOfGameText state)
    state

let hasFatalEnergyState state =
    let enterprise = state.Enterprise
    let totalEnergy = enterprise.Energy + enterprise.ShieldEnergy

    totalEnergy <= 10
    || (enterprise.Energy <= 10 && enterprise.ShieldControl < 0.0)

let checkForFatalErrors state =
    if state.EndOfGameReason.IsNone && hasFatalEnergyState state then
        { state with
            EndOfGameReason = Some Endings.FatalError }
    else
        state

let getCondition state =
    let quadrant = currentQuadrant state

    if state.Enterprise.IsDocked then
        Condition.Docked
    else if quadrant.Klingons > 0 then
        Condition.Red
    else if state.Enterprise.Energy < initialEnergy / 10 then
        Condition.Yellow
    else
        Condition.Green

let refreshCondition state =
    { state with
        Enterprise =
            { state.Enterprise with
                Condition = getCondition state } }

let updateDocking state =
    let quadrant = currentQuadrant state
    let sectorX, sectorY = state.CurrentSector
    let mutable adjacentStarbase = false

    for x in sectorX - 1 .. sectorX + 1 do
        for y in sectorY - 1 .. sectorY + 1 do
            if x >= 0 && x < maxSectors && y >= 0 && y < maxSectors then
                match quadrant.Sectors[x, y] with
                | Starbase _ -> adjacentStarbase <- true
                | _ -> ()

    if adjacentStarbase then
        printfn " SHIELDS DROPPED FOR DOCKING PURPOSES"

        { state with
            Enterprise =
                { state.Enterprise with
                    Energy = initialEnergy
                    ShieldEnergy = initialShieldStrength
                    Torpedoes = initialTorpedoes
                    IsDocked = true } }
        |> refreshCondition
    elif state.Enterprise.IsDocked || state.Enterprise.Condition = Condition.Docked then
        let undockedState =
            { state with
                Enterprise =
                    { state.Enterprise with
                        IsDocked = false } }

        refreshCondition undockedState
    else
        state

let shortRangeScan state =
    let state = updateDocking state |> refreshCondition

    if state.Enterprise.ShortRangeSensors < 0 then
        printfn ""
        printfn "*** SHORT RANGE SENSORS ARE OUT ***"
        printfn ""
        state
    else
        let printSector (sectors: Sector array2d) line =

            let printIt sector =
                match sector with
                | Klingon k -> " " + k.Symbol
                | Enterprise e -> " " + e.Symbol
                | Star s -> " " + s.Symbol
                | Starbase s -> " " + s.Symbol
                | EmptySpace e -> " " + e.Symbol

            sectorRange |> List.map (fun i -> printIt sectors[line, i]) |> String.concat ""


        let srs =
            let sectors = (currentQuadrant state).Sectors

            [ ""
              $"SHORT RANGE SCAN FOR QUADRANT {(quadrantName state.CurrentQuadrant)}"
              ""
              " +--1---2---3---4---5---6---7---8-+"
              $"1|{printSector sectors 0}|1        STARDATE            {state.StarDate:N1}"
              $"2|{printSector sectors 1}|2        CONDITION           {getConditionStr state.Enterprise}"
              $"3|{printSector sectors 2}|3        QUADRANT            {fst state.CurrentQuadrant + 1},{snd state.CurrentQuadrant + 1}"
              $"4|{printSector sectors 3}|4        SECTOR              {fst state.CurrentSector + 1},{snd state.CurrentSector + 1}"
              $"5|{printSector sectors 4}|5        PHOTO TORPEDOES     {state.Enterprise.Torpedoes}"
              $"6|{printSector sectors 5}|6        TOTAL ENERGY        {state.Enterprise.Energy + state.Enterprise.ShieldEnergy}"
              $"7|{printSector sectors 6}|7        SHIELDS             {state.Enterprise.ShieldEnergy}"
              $"8|{printSector sectors 7}|8        KLINGONS REMAINING  {state.TotalKlingons}"
              " +--------------------------------+" ]

        printList srs
        state

let changeQuadrant (random: Random) state newQuadrant =

    let randomSectorIndexs =
        Seq.initInfinite (fun _ -> (random.Next(0, maxSectors), random.Next(0, maxSectors)))
        |> Seq.distinct
        |> Seq.take (40)
        |> Seq.toArray

    let quadrant = state.Galaxy.Quadrants[fst newQuadrant, snd newQuadrant]

    clearSectors quadrant
    let mutable cnt = 0

    printfn ""
    printfn $"NOW ENTERING {quadrantName newQuadrant} QUADRANT . . ."

    if quadrant.Klingons > 0 then
        printfn "COMBAT AREA **** CONDITION RED"

        if (state.Enterprise.ShieldEnergy < 200) then
            printfn "SHIELDS DANGEROUSLY LOW"

        quadrant.Sectors[fst randomSectorIndexs[0], snd randomSectorIndexs[0]] <-
            copyEnterprise
                { state.Enterprise with
                    Condition = Condition.Red
                    IsDocked = false
                    SectorId = randomSectorIndexs[cnt] }
    else
        quadrant.Sectors[fst randomSectorIndexs[0], snd randomSectorIndexs[0]] <-
            copyEnterprise
                { state.Enterprise with
                    SectorId = randomSectorIndexs[cnt]
                    IsDocked = false
                    Condition = Condition.Green }

    cnt <- cnt + 1

    [ 0 .. quadrant.Klingons - 1 ]
    |> List.iter (fun _ ->
        let newKlingonSector = randomSectorIndexs[cnt]
        quadrant.Sectors[fst newKlingonSector, snd newKlingonSector] <- createKlingon random newKlingonSector
        cnt <- cnt + 1)

    [ 0 .. quadrant.Starbases - 1 ]
    |> List.iter (fun _ ->
        let newStarbaseSector = randomSectorIndexs[cnt]
        quadrant.Sectors[fst newStarbaseSector, snd newStarbaseSector] <- createStarbase newStarbaseSector
        cnt <- cnt + 1)

    [ 0 .. quadrant.Stars - 1 ]
    |> List.iter (fun _ ->
        let newStarSector = randomSectorIndexs[cnt]
        quadrant.Sectors[fst newStarSector, snd newStarSector] <- createStar newStarSector
        cnt <- cnt + 1)

    let newState =
        { state with
            CurrentSector = randomSectorIndexs[0]
            CurrentQuadrant = newQuadrant
            DamageRepairDelay = 0.5 * random.NextDouble()
            Enterprise =
                match quadrant.Sectors[fst randomSectorIndexs[0], snd randomSectorIndexs[0]] with
                | Enterprise e -> e
                | _ -> state.Enterprise }
        |> refreshCondition

    quadrant.Sectors[fst newState.CurrentSector, snd newState.CurrentSector] <-
        copyEnterprise newState.Enterprise

    newState

(* 2590 *)
let moveKlingons (random: Random) (quadrant: Quadrant) =
    clearKlingonSectors quadrant

    let randomSectorIndexs =
        Seq.initInfinite (fun _ -> (random.Next(0, maxSectors), random.Next(0, maxSectors)))
        |> Seq.distinct
        |> Seq.where (fun (x, y) ->
            match quadrant.Sectors[x, y] with
            | EmptySpace _ -> true
            | _ -> false)
        |> Seq.take quadrant.Klingons
        |> Seq.toArray

    randomSectorIndexs
    |> Array.iter (fun newKlingonSector ->
        quadrant.Sectors[fst newKlingonSector, snd newKlingonSector] <- createKlingon random newKlingonSector)

let startGameText state newState =
    [ "YOUR ORDERS ARE AS FOLLOWS:"
      $"   DESTROY THE {state.TotalKlingons} KLINGON WARSHIPS WHICH HAVE INVADED"
      "   THE GALAXY BEFORE THEY CAN ATTACK FEDERATION HEADQUARTERS"
      $"   ON STARDATE {(state.StarDate + double state.NumberOfStarDays):N2}. THIS GIVES YOU {(state.NumberOfStarDays)} DAYS. THERE ARE {state.TotalStarbases}"
      "   STARBASES IN THE GALAXY FOR RESUPPLYING YOUR SHIP."
      "   YOUR MISSION BEGINS WITH YOUR STARSHIP LOCATED"
      $"   IN THE GALACTIC QUADRANT {(quadrantName newState.CurrentQuadrant)}" ]

let startGame (random: Random) state =
    let newQuadrant = (random.Next(0, maxQuadrants), random.Next(0, maxQuadrants))
    let preparedState = ensureAtLeastOneStarbase state newQuadrant
    let newState = changeQuadrant random preparedState newQuadrant
    printList (startGameText preparedState newState)
    newState

let normaliseCourse course =
    let wrapped = if course = 9.0 then 1.0 else course

    if wrapped >= 1.0 && wrapped < 9.0 then
        Some(wrapped - 1.0)
    else
        None

let getCourseVector (directions: int array2d) course =
    let lowerIndex = int course
    let fraction = course - double lowerIndex

    let x =
        double directions[lowerIndex, 0]
        + double (directions[lowerIndex + 1, 0] - directions[lowerIndex, 0]) * fraction

    let y =
        double directions[lowerIndex, 1]
        + double (directions[lowerIndex + 1, 1] - directions[lowerIndex, 1]) * fraction

    x, y

let getCourse () : double option =
    let courseError () =
        printfn ""
        printfn "   LT. SULU REPORTS, 'INCORRECT COURSE DATA, SIR!'"
        printfn ""

    let course = inputDouble "COURSE (1-9) "

    match normaliseCourse course with
    | Some adjustedCourse -> Some adjustedCourse
    | None ->
        courseError ()
        None

let getWarp state : (int * double) option =
    let warpError warpSpeed =
        printfn "   CHIEF ENGINEER SCOTT REPORTS, 'THE ENGINES WON'T TAKE"
        printfn $"   WARP {warpSpeed}!'"
        printfn ""

    let warpRange =
        if state.Enterprise.WarpEngines < 0 then
            "WARP FACTOR (0-0.2) "
        else
            "WARP FACTOR (0-8) "

    let warpFactor = inputDouble warpRange

    if state.Enterprise.WarpEngines < 0 && warpFactor > 0.2 then
        printfn "WARP ENGINES ARE DAMAGED.  MAXIUM SPEED = WARP 0.2"
        None
    else if warpFactor > 0 && warpFactor <= 8 then
        let n = int (warpFactor * 8.0 + 0.5)

        if state.Enterprise.Energy - n >= 0 then
            Some(n, warpFactor)
        else
            printfn $"ENGINEERING REPORTS 'INSUFFICIENT ENERGY AVAILABLE FOR MANEUVERING AT WARP {warpFactor}!'"

            if not (hasFatalEnergyState state) then
                printfn
                    $"DEFLECTOR CONTROL ROOM ACKNOWLEDGES {state.Enterprise.ShieldEnergy} UNITS OF ENERGY PRESENTLY DEPLOYED TO SHIELDS."

            None
    else if warpFactor = 0.0 then
        None
    else
        warpError warpFactor
        None

let useShieldEnergy state warpSpeed =
    let remainingEnergy = state.Enterprise.Energy - warpSpeed - 10

    let updatedState =
        if remainingEnergy >= 0 then
            { state with
                Enterprise =
                    { state.Enterprise with
                        Energy = remainingEnergy } }
        else
            printfn "SHIELD CONTROL SUPPLIES ENERGY TO COMPLETE THE MANEUVER."
            let shieldEnergy = max 0 (state.Enterprise.ShieldEnergy + remainingEnergy)

            { state with
                Enterprise =
                    { state.Enterprise with
                        ShieldEnergy = shieldEnergy
                        Energy = 0 } }

    refreshCondition updatedState

let navigateQuadrant (random: Random) state x y (warpFactor: double) =
    if
        fst state.CurrentQuadrant + x < 0
        || fst state.CurrentQuadrant + x > maxQuadrants - 1
        || snd state.CurrentQuadrant + y < 0
        || snd state.CurrentQuadrant + y > maxQuadrants - 1
    then
        printfn "LT. UHURA REPORTS MESSAGE FROM STARFLEET COMMAND:"
        printfn "  'PERMISSION TO ATTEMPT CROSSING OF GALACTIC PERIMETER"
        printfn "  IS HEREBY *DENIED*.  SHUT DOWN YOUR ENGINES.'"
        printfn "CHIEF ENGINEER SCOTT REPORTS  'WARP ENGINES SHUT DOWN"

        printfn
            $@"AT SECTOR {fst state.CurrentSector + 1},{snd state.CurrentSector + 1} 
            OF QUADRANT {fst state.CurrentQuadrant + 1},{snd state.CurrentQuadrant + 1}"

        { state with
            StarDate = state.StarDate + 1.0 }
    else
        let newQuadrant = (fst state.CurrentQuadrant + x, snd state.CurrentQuadrant + y)

        changeQuadrant random state newQuadrant

let getDecimalPart num = num - Math.Truncate((double num))

(* LINE 6000 *)
let klingonsShooting (random: Random) state =
    let quadrant = currentQuadrant state
    let mutable shieldUnits = state.Enterprise.ShieldEnergy
    let mutable enterprise = state.Enterprise
    let mutable destroyed = false

    if quadrant.Klingons > 0 then
        if state.Enterprise.IsDocked then
            printf "STARBASE SHIELDS PROTECT THE ENTERPRISE"
        else
            quadrant.Sectors
            |> Array2D.iteri (fun i j sector ->
                match sector with
                | Klingon k when not destroyed ->
                    let distance =
                        Computer.getDistance
                            (double (fst k.SectorId - fst state.CurrentSector))
                            (double (snd k.SectorId - snd state.CurrentSector))

                    let h = double k.ShieldStrength / distance * (random.NextDouble() + 2.0)

                    shieldUnits <- shieldUnits - int h

                    quadrant.Sectors[i, j] <-
                        copyKlingon
                            { k with
                                ShieldStrength = int (double k.ShieldStrength / 3.0 + random.NextDouble()) }

                    printfn $"{h:N2} UNIT HIT ON ENTERPRISE FROM SECTOR {fst k.SectorId + 1},{snd k.SectorId + 1}"

                    if shieldUnits > 0 then
                        printfn $"   <SHIELDS DOWN TO {shieldUnits} UNITS>"

                        if h > 20 then
                            if random.NextDouble() > 0.6 || h / double shieldUnits <= 0.02 then
                                ()
                            else
                                let r1 = fnr random
                                let v = int (h / double shieldUnits - 0.5 * random.NextDouble())
                                enterprise <- setDevice enterprise r1 -v
                                printfn $"DAMAGE CONTROL REPORTS '{getDeviceName r1} DAMAGED BY THE HIT'"
                    else
                        destroyed <- true

                | _ -> ())

    let newState =
        { state with
            Enterprise =
                { enterprise with
                    ShieldEnergy = shieldUnits } }
        |> refreshCondition

    if destroyed then
        { newState with
            EndOfGameReason = Some Endings.NoEnergy }
    else
        newState

let navigateSector (random: Random) state course warpSpeed =
    if warpSpeed <= 0 then
        state
    else
        let x1, x2 = getCourseVector state.DirectionArray course
        let quadrant = currentQuadrant state
        let startSector = state.CurrentSector

        let moveEnterpriseTo state targetSector =
            let newState =
                match state.Enterprise.IsDocked with
                | true ->
                    { state with
                        Enterprise =
                            { state.Enterprise with
                                IsDocked = false } }
                | false -> state

            let movedState =
                { newState with
                    CurrentSector = targetSector
                    Enterprise =
                        { newState.Enterprise with
                            SectorId = targetSector } }
                |> refreshCondition

            quadrant.Sectors
            |> Array2D.iteri (fun i j sector ->
                match sector with
                | Enterprise _ -> quadrant.Sectors[i, j] <- createEmptySpace (i, j)
                | _ -> ()

                if i = fst targetSector && j = snd targetSector then
                    quadrant.Sectors[i, j] <-
                        copyEnterprise movedState.Enterprise)

            movedState

        quadrant.Sectors[fst startSector, snd startSector] <- createEmptySpace startSector
        let mutable shipX = double (fst startSector)
        let mutable shipY = double (snd startSector)
        let mutable result: State option = None

        for _ in 1..warpSpeed do
            if result.IsNone then
                let nextX = shipX + x1
                let nextY = shipY + x2

                if
                    nextX < 0.0
                    || nextX >= double maxSectors
                    || nextY < 0.0
                    || nextY >= double maxSectors
                then
                    quadrant.Sectors[fst startSector, snd startSector] <-
                        copyEnterprise state.Enterprise

                    let quadrantX, quadrantY = state.CurrentQuadrant
                    let quadrantDeltaX = int (Math.Floor(nextX / double maxSectors))
                    let quadrantDeltaY = int (Math.Floor(nextY / double maxSectors))
                    let newQuadrant = (quadrantX + quadrantDeltaX, quadrantY + quadrantDeltaY)

                    result <-
                        if
                            fst newQuadrant < 0
                            || fst newQuadrant >= maxQuadrants
                            || snd newQuadrant < 0
                            || snd newQuadrant >= maxQuadrants
                        then
                            Some(navigateQuadrant random state quadrantDeltaX quadrantDeltaY 0.0)
                        else
                            Some(changeQuadrant random state newQuadrant)
                else
                    let previousX = shipX
                    let previousY = shipY
                    shipX <- nextX
                    shipY <- nextY
                    let cellX = int shipX
                    let cellY = int shipY

                    match quadrant.Sectors[cellX, cellY] with
                    | EmptySpace _ -> ()
                    | Klingon _ | Star _ | Starbase _ ->
                        shipX <- previousX
                        shipY <- previousY

                        printfn
                            $"WARP ENGINES SHUT DOWN AT SECTOR {int shipX + 1},{int shipY + 1} DUE TO BAD NAVIGATION"

                        result <- Some(moveEnterpriseTo state (int shipX, int shipY))
                    | Enterprise _ -> ()

        match result with
        | Some finishedState -> finishedState
        | None -> moveEnterpriseTo state (int shipX, int shipY)

let repairDamagedDevices (warpFactor: double) (enterprise: Enterprise) =
    let repairIncrement = if warpFactor >= 1.0 then 1.0 else warpFactor
    let mutable repairedEnterprise = enterprise

    for i in [ 1..8 ] do
        if getDevice repairedEnterprise i < 0 then
            repairedEnterprise <- setDevice repairedEnterprise i repairIncrement
            let v = getDevice repairedEnterprise i

            if v > -0.1 && v < 0 then
                repairedEnterprise <- setDevice repairedEnterprise i (-0.1 - v)

            if getDevice repairedEnterprise i >= 0 then
                printfn $"DAMAGE CONTROL REPORT {getDeviceName i} REPAIR COMPLETED"

    repairedEnterprise

let navigate (random: Random) state =
    let course = getCourse ()

    (* 2702 *)
    let klingonsFire state warpFactor =
        moveKlingons random (currentQuadrant state)
        let newState = klingonsShooting random state

        if newState.EndOfGameReason.IsSome then
            newState
        else
            let mutable enterprise = repairDamagedDevices warpFactor newState.Enterprise

            if random.NextDouble() <= 0.2 then
                let device = fnr random

                if random.NextDouble() < 0.6 then
                    let v = getDevice enterprise device
                    enterprise <- setDevice enterprise device (v - (random.NextDouble() * 5.0 + 1.0))
                    printfn $"DAMAGE CONTROL REPORT: {getDeviceName device} DAMAGED"
                else
                    let v = getDevice enterprise device
                    enterprise <- setDevice enterprise device (v + (random.NextDouble() * 3.0 + 1.0))
                    printfn $"DAMAGE CONTROL REPORT: {getDeviceName device} STATE OF REPAIR IMPROVED"
                    printfn ""

            { newState with
                Enterprise = enterprise }

    match course with
    | None -> state
    | Some course ->
        let warp = getWarp state
        printfn ""

        match warp with
        | None -> checkForFatalErrors state
        | Some warp ->
            let (warpSpeed, warpFactor) = warp
            let mutable s1 = klingonsFire state warpFactor

            if s1.EndOfGameReason.IsSome then
                s1
            else
                let mutable t8 = 1.0

                if warpFactor < 1 then
                    t8 <- double (int (10.0 * warpFactor)) / 10.0

                s1 <- { s1 with StarDate = s1.StarDate + t8 }

                if s1.StarDate > s1.StartedOnStardate + double s1.NumberOfStarDays then
                    { s1 with
                        EndOfGameReason = Some Endings.TooLong }
                else
                    s1 <- navigateSector random s1 course warpSpeed
                    let movedState = useShieldEnergy s1 warpSpeed

                    if movedState.EndOfGameReason.IsSome then
                        movedState
                    else
                        shortRangeScan movedState

let longRangeScan state =
    let getQuadrant state qadrantId : Quadrant option =
        if
            (fst qadrantId) < 0
            || (fst qadrantId) >= maxQuadrants
            || (snd qadrantId) < 0
            || (snd qadrantId) >= maxQuadrants
        then
            None
        else
            Some state.Galaxy.Quadrants[fst qadrantId, snd qadrantId]

    if state.Enterprise.LongRangeSensors < 0 then
        printfn "LONG RANGE SENSORS ARE INOPERABLE."
    else
        printfn $"LONG RANGE SCAN FOR QUADRANT {quadrantName state.CurrentQuadrant}"
        printfn "   "
        printfn "+-----+-----+-----+"

        for i = fst state.CurrentQuadrant - 1 to fst state.CurrentQuadrant + 1 do
            for j = snd state.CurrentQuadrant - 1 to snd state.CurrentQuadrant + 1 do
                match getQuadrant state (i, j) with
                | None -> printf "| *** "
                | Some q -> printf $"| {q.Klingons:D1}{q.Starbases:D1}{q.Stars:D1} "

            printfn "|"
            printfn "+-----+-----+-----+"

    state

let private getKlingonsDestroyed (random: Random) state quadrant energy =
    let mutable klingonsDestroyed = 0

    quadrant.Sectors
    |> Array2D.iteri (fun i j sector ->
        match sector with
        | Klingon k ->
            let distance =
                Computer.getDistance
                    (double (fst k.SectorId - fst state.CurrentSector))
                    (double (snd k.SectorId - snd state.CurrentSector))

            let h = (energy / distance) * (random.NextDouble() + 2.0)

            if h <= 0.15 * double k.ShieldStrength then
                printfn $"SENSORS SHOW NO DAMAGE TO ENEMY AT {fst k.SectorId + 1},{snd k.SectorId + 1}"
            else
                printfn $"{int h} UNIT HIT ON KLINGON AT SECTOR {fst k.SectorId + 1}, {snd k.SectorId + 1}"

                if k.ShieldStrength - int h <= 0 then
                    printfn "**** KLINGON DESTROYED ****"
                    quadrant.Sectors[i, j] <- createEmptySpace (i, j)
                    klingonsDestroyed <- klingonsDestroyed + 1
                else
                    printfn $"   (SENSORS SHOW {k.ShieldStrength} UNITS REMAINING)"

                    quadrant.Sectors[i, j] <-
                        copyKlingon
                            { k with
                                ShieldStrength = k.ShieldStrength - int h }
        | _ -> ())

    klingonsDestroyed

let firePhasers (random: Random) state =
    let getPhaserUnits () =
        let energy = state.Enterprise.Energy
        printfn $"ENERGY AVAILABLE = {energy} UNITS"
        inputDoubleInRange "NUMBER OF UNITS TO FIRE: " [ 0..energy ]

    if state.Enterprise.PhaserControl < 0 then
        printfn "PHASER CONTROL IS INOPERABLE."
        state
    else
        let klingons = getKlingons state

        if klingons.Length = 0 then
            printfn ""
            printfn "SCIENCE OFFICER SPOCK REPORTS  'SENSORS SHOW NO ENEMY SHIPS IN THIS QUADRANT'"
            state
        else
            if state.Enterprise.LibraryComputer < 0 then
                printfn "COMPUTER FAILURE HAMPERS ACCURACY"

            printfn "PHASERS LOCKED ON TARGET;  "

            let mutable energyUsed = getPhaserUnits ()

            if state.Enterprise.ShieldControl < 0 then
                energyUsed <- energyUsed * random.NextDouble()

            let quadrant = currentQuadrant state

            let klingonsDestroyed =
                getKlingonsDestroyed random state quadrant (energyUsed / double klingons.Length)

            state.Galaxy.Quadrants[fst state.CurrentQuadrant, snd state.CurrentQuadrant] <-
                { quadrant with
                    Klingons = quadrant.Klingons - klingonsDestroyed }

            let s1 =
                { state with
                    TotalKlingons = (state.TotalKlingons - klingonsDestroyed)
                    Enterprise =
                        { state.Enterprise with
                            Energy = state.Enterprise.Energy - int energyUsed } }
                |> refreshCondition

            let afterVolley = klingonsShooting random s1

            if afterVolley.EndOfGameReason.IsSome then
                afterVolley
            else
                shortRangeScan afterVolley

(* 4700 *)
let photonTorpedoes (random: Random) state =
    let getCourse () : double option =
        let courseError = [ ""; "ENSIGN CHEKOV REPORTS, 'INCORRECT COURSE DATA, SIR!'"; "" ]

        let course = inputDouble "PHOTON TORPEDO COURSE (1-8) "

        match normaliseCourse course with
        | Some adjustedCourse -> Some adjustedCourse
        | None ->
            printList courseError
            None

    let canUsePhotonTorpedoes state =
        if state.Enterprise.Torpedoes > 0 then
            if state.Enterprise.PhotonTubes >= 0 then
                let course = getCourse ()

                match course with
                | Some c -> (true, c)
                | None -> (false, 0)
            else
                printfn "PHOTON TUBES ARE NOT OPERATIONAL"
                (false, 0)
        else
            printfn "ALL PHOTON TORPEDOES EXPENDED"
            (false, 0)

    let (canFire, course) = canUsePhotonTorpedoes state
    let mutable klingonsDestroyed = 0
    let mutable starbasesDestroyed = 0
    let newState = state

    if canFire then
        let x1, x2 = getCourseVector state.DirectionArray course

        let mutable x = double (fst state.CurrentSector)
        let mutable y = double (snd state.CurrentSector)

        printfn "TORPEDO TRACK:"
        let mutable flag = true

        while flag do
            x <- x + x1
            y <- y + x2
            let x3 = int (x + 0.5)
            let y3 = int (y + 0.5)

            if x3 < 0 || x3 > maxSectors - 1 || y3 < 0 || y3 > maxSectors - 1 then
                printfn "TORPEDO MISSED"
                flag <- false
            else
                printfn $"               {x3 + 1},{y3 + 1}"
                let quadrant = currentQuadrant newState
                let sector = quadrant.Sectors[x3, y3]

                flag <-
                    match sector with
                    | EmptySpace e -> true
                    | Klingon k ->
                        printfn "*** KLINGON DESTROYED ***"
                        quadrant.Sectors[x3, y3] <- createEmptySpace (x3, y3)

                        newState.Galaxy.Quadrants[fst state.CurrentQuadrant, snd state.CurrentQuadrant] <-
                            { quadrant with
                                Klingons = quadrant.Klingons - 1 }

                        klingonsDestroyed <- klingonsDestroyed + 1
                        false
                    | Star s ->
                        printfn $"STAR AT {x3 + 1}, {y3 + 1} ABSORBED TORPEDO ENERGY."
                        false
                    | Starbase s ->
                        printfn $"*** STARBASE DESTROYED ***"
                        starbasesDestroyed <- starbasesDestroyed + 1
                        quadrant.Sectors[x3, y3] <- createEmptySpace (x3, y3)

                        newState.Galaxy.Quadrants[fst state.CurrentQuadrant, snd state.CurrentQuadrant] <-
                            { quadrant with
                                Starbases = quadrant.Starbases - 1 }

                        if newState.TotalStarbases = 1 then
                            printfn " THAT DOES IT, CAPTAIN!!  YOU ARE HEREBY RELIEVED OF COMMAND"
                            printfn "AND SENTENCED TO 99 STARDATES AT HARD LABOR ON CYGNUS 12!!"
                        else
                            printfn $"STARFLEET COMMAND REVIEWING YOUR RECORD TO CONSIDER"
                            printfn "COURT MARTIAL!!"

                        false
                    | _ -> false

        let s1 =
            { newState with
                TotalKlingons = (state.TotalKlingons - klingonsDestroyed)
                TotalStarbases = (state.TotalStarbases - starbasesDestroyed)
                Enterprise =
                    { state.Enterprise with
                        Energy = state.Enterprise.Energy - 2
                        Torpedoes = state.Enterprise.Torpedoes - 1 } }
            |> refreshCondition

        let afterVolley = klingonsShooting random s1

        if afterVolley.EndOfGameReason.IsSome then
            afterVolley
        else
            shortRangeScan afterVolley
    else
        state

(* 5530 *)
let shieldControl state =
    let doShieldControl state =
        if state.Enterprise.ShieldControl >= 0 then
            printfn $"ENERGY AVAILABLE = {state.Enterprise.Energy + state.Enterprise.ShieldEnergy}"
            let shieldEnergy = inputInteger "NUMBER OF UNITS TO SHIELDS: "

            match shieldEnergy with
            | shieldEnergy when shieldEnergy > state.Enterprise.Energy + state.Enterprise.ShieldEnergy ->
                printfn "SHIELD CONTROL REPORTS  'THIS IS NOT THE FEDERATION TREASURY.'"
                printfn "<SHIELDS UNCHANGED>"
                state
            | shieldEnergy when shieldEnergy < 0 || shieldEnergy = state.Enterprise.ShieldEnergy ->
                printfn "<SHIELDS UNCHANGED>"
                state
            | shieldEnergy when shieldEnergy > state.Enterprise.Energy + state.Enterprise.ShieldEnergy ->
                printfn "SHIELD CONTROL REPORTS  'THIS IS NOT THE FEDERATION TREASURY.'"
                printfn "<SHIELDS UNCHANGED>"
                state
            | _ ->
                printfn $"DEFLECTOR CONTROL ROOM REPORTS SHIELDS NOW AT {shieldEnergy} UNITS"
                let wrk = state.Enterprise.Energy + state.Enterprise.ShieldEnergy - shieldEnergy

                { state with
                    Enterprise =
                        { state.Enterprise with
                            ShieldEnergy = shieldEnergy
                            Energy = wrk } }
                |> refreshCondition
        else
            printfn "SHIELD CONTROL INOPERABLE"
            state

    printfn ""
    doShieldControl state


(* 5690 *)
let damageControl state : State =
    let enterprise = state.Enterprise

    if enterprise.DamageControl >= 0 then
        printList (getDamage enterprise)
    else
        printfn "DAMAGE CONTROL REPORT NOT AVAILABLE"

    if not enterprise.IsDocked then
        state
    else
        let damagedDeviceNumbers =
            [ for deviceNo in 1..8 do
                  if getDevice enterprise deviceNo < 0 then
                      yield deviceNo ]

        if damagedDeviceNumbers.IsEmpty then
            state
        else
            let repairTimeCandidate =
                0.1 * double damagedDeviceNumbers.Length + state.DamageRepairDelay

            let repairTime =
                if repairTimeCandidate >= 1.0 then
                    0.9
                else
                    repairTimeCandidate

            let displayedRepairTime = Math.Floor(repairTime * 100.0) / 100.0
            printfn ""
            printfn "TECHNICIANS STANDING BY TO EFFECT REPAIRS TO YOUR SHIP;"
            printfn $"ESTIMATED TIME TO REPAIR: {displayedRepairTime:F2} STARDATES"
            let answer = inputString "WILL YOU AUTHORIZE THE REPAIR ORDER (Y/N) "

            if answer <> "Y" then
                state
            else
                let mutable repairedEnterprise = enterprise

                for deviceNo in damagedDeviceNumbers do
                    let damage = getDevice repairedEnterprise deviceNo
                    repairedEnterprise <- setDevice repairedEnterprise deviceNo -damage

                let repairedState =
                    { state with
                        StarDate = state.StarDate + repairTime + 0.1
                        Enterprise = repairedEnterprise }

                printList (getDamage repairedEnterprise)
                repairedState

let mainLoop (random: Random) =
    let menu =
        [ { Command = "NAV"
            Text = "TO SET COURSE"
            Function = navigate random
            Exit = false }
          { Command = "SRS"
            Text = "FOR SHORT RANGE SENSOR SCAN"
            Function = shortRangeScan
            Exit = false }
          { Command = "LRS"
            Text = "FOR LONG RANGE SENSOR SCAN"
            Function = longRangeScan
            Exit = false }
          { Command = "PHA"
            Text = "TO FIRE PHASERS"
            Function = firePhasers random
            Exit = false }
          { Command = "TOR"
            Text = "TO FIRE PHOTON TORPEDOES"
            Function = photonTorpedoes random
            Exit = false }
          { Command = "SHE"
            Text = "FOR SHIELD CONTROL"
            Function = shieldControl
            Exit = false }
          { Command = "DAM"
            Text = "TO GET DAMAGE REPORTS"
            Function = damageControl
            Exit = false }
          { Command = "COM"
            Text = "TO CALL ON LIBRARY-COMPUTER"
            Function = Computer.computer
            Exit = false }
          { Command = "XXX"
            Text = "TO RESIGN YOUR COMMAND"
            Function = id
            Exit = true } ]

    let rec runGame state =
        let cmd = inputValidMenuOption "COMMAND? " menu

        let nextState =
            if cmd.Exit then
                cmd.Function
                    { state with
                        EndOfGameReason = Some Endings.Quit }
            else
                cmd.Function state

        let nextState =
            if nextState.EndOfGameReason.IsNone && nextState.TotalKlingons = 0 then
                { nextState with
                    EndOfGameReason = Some Endings.Won }
            else
                nextState

        let nextState =
            if nextState.EndOfGameReason.IsNone then
                checkForFatalErrors nextState
            else
                nextState

        match nextState.EndOfGameReason with
        | Some _ -> endOfGame nextState
        | None -> runGame nextState

    startGame random (createState random)
    |> shortRangeScan
    |> runGame


[<EntryPoint>]
let main argv =
    printList (drawEnterprise ())
    let random = Random()

    try
        let finalState = mainLoop random

        match finalState.EndOfGameReason with
        | Some Endings.Won
        | Some Endings.Quit -> 0
        | Some _ -> 1
        | None -> 0
    with :? System.IO.EndOfStreamException ->
        0
