module Bot

open System
open Domain
open Enterprise
open Quadrant
open State

type QuadrantSummary =
    { Klingons: int
      Starbases: int
      Stars: int }

type BotObservation =
    { Quadrant: QuadrantId
      Sector: SectorId
      Enterprise: Enterprise
      KlingonsHere: SectorId list
      StarbasesHere: SectorId list
      StarsHere: SectorId list
      AdjacentQuadrants: Map<QuadrantId, QuadrantSummary>
      ShortRangeSensorsOk: bool
      LongRangeSensorsOk: bool }

type BotMemory =
    { VisitedQuadrants: Set<QuadrantId>
      KnownQuadrants: Map<QuadrantId, QuadrantSummary> }

type BotAction =
    | ShortRangeScan
    | Navigate of course: int * warpFactor: double
    | FirePhasers of units: int
    | FireTorpedoes of course: int
    | SetShields of units: int
    | RequestRepair

let emptyMemory =
    { VisitedQuadrants = Set.empty
      KnownQuadrants = Map.empty }

let private summaryOf (quadrant: Quadrant) =
    { Klingons = quadrant.Klingons
      Starbases = quadrant.Starbases
      Stars = quadrant.Stars }

let observe (state: State) =
    let enterprise = state.Enterprise
    let quadrant = currentQuadrant state
    let shortOk = enterprise.ShortRangeSensors >= 0.0
    let longOk = enterprise.LongRangeSensors >= 0.0

    let positions predicate =
        if not shortOk then
            []
        else
            [ for x in sectorRange do
                  for y in sectorRange do
                      if predicate quadrant.Sectors[x, y] then
                          yield (x, y) ]

    let klingons =
        positions (fun sector ->
            match sector with
            | Sector.Klingon _ -> true
            | _ -> false)

    let starbases =
        positions (fun sector ->
            match sector with
            | Sector.Starbase _ -> true
            | _ -> false)

    let stars =
        positions (fun sector ->
            match sector with
            | Sector.Star _ -> true
            | _ -> false)

    let adjacent =
        if not longOk then
            Map.empty
        else
            let quadrantX, quadrantY = state.CurrentQuadrant

            [ for dx in -1..1 do
                  for dy in -1..1 do
                      if dx <> 0 || dy <> 0 then
                          let x = quadrantX + dx
                          let y = quadrantY + dy

                          if x >= 0 && x < maxQuadrants && y >= 0 && y < maxQuadrants then
                              yield ((x, y), summaryOf state.Galaxy.Quadrants[x, y]) ]
            |> Map.ofList

    { Quadrant = state.CurrentQuadrant
      Sector = state.CurrentSector
      Enterprise = enterprise
      KlingonsHere = klingons
      StarbasesHere = starbases
      StarsHere = stars
      AdjacentQuadrants = adjacent
      ShortRangeSensorsOk = shortOk
      LongRangeSensorsOk = longOk }

let private courseForVector dx dy =
    match sign dx, sign dy with
    | 0, 1 -> 1
    | -1, 1 -> 2
    | -1, 0 -> 3
    | -1, -1 -> 4
    | 0, -1 -> 5
    | 1, -1 -> 6
    | 1, 0 -> 7
    | _ -> 8

let private courseForVectorChecked dx dy =
    if dx = 0 && dy = 0 then None else Some(courseForVector dx dy)

let private hasAnyDamage (enterprise: Enterprise) =
    [ 1..8 ] |> List.exists (fun deviceNo -> getDevice enterprise deviceNo < 0)

let private needsResupply (observation: BotObservation) =
    let enterprise = observation.Enterprise
    let totalEnergy = enterprise.Energy + enterprise.ShieldEnergy
    totalEnergy < 1200 || enterprise.Torpedoes < 3 || hasAnyDamage enterprise

let private occupiedCells (observation: BotObservation) =
    Set.unionMany
        [ Set.ofList observation.KlingonsHere
          Set.ofList observation.StarbasesHere
          Set.ofList observation.StarsHere ]

let private insideBoard (x, y) =
    x >= 0 && x < maxSectors && y >= 0 && y < maxSectors

let private findPath (blocked: Set<SectorId>) (start: SectorId) (isGoal: SectorId -> bool) =
    let neighbours (x, y) =
        [ (x + 1, y)
          (x - 1, y)
          (x, y + 1)
          (x, y - 1) ]
        |> List.filter insideBoard

    let rec search (frontier: (SectorId * SectorId list) list) (visited: Set<SectorId>) =
        match frontier with
        | [] -> None
        | (position, reversePath) :: rest ->
            if isGoal position then
                Some(List.rev reversePath)
            else
                let nextPositions =
                    neighbours position
                    |> List.filter (fun next -> not (blocked.Contains next) && not (visited.Contains next))

                let nextVisited = nextPositions |> List.fold (fun set cell -> set |> Set.add cell) visited

                let nextFrontier =
                    rest
                    @ [ for next in nextPositions do
                            yield (next, next :: reversePath) ]

                search nextFrontier nextVisited

    search [ (start, [ start ]) ] (Set.singleton start)

let private navigationFromPath (observation: BotObservation) (path: SectorId list) =
    match path with
    | []
    | [ _ ] -> None
    | start :: next :: remaining ->
        let firstDx = fst next - fst start
        let firstDy = snd next - snd start

        let rec countRun steps previous remaining =
            match remaining with
            | [] -> steps
            | current :: rest when fst current - fst previous = firstDx && snd current - snd previous = firstDy ->
                countRun (steps + 1) current rest
            | _ -> steps

        let requestedSteps = countRun 1 next remaining
        let enterprise = observation.Enterprise
        let steps = if enterprise.WarpEngines < 0.0 then min requestedSteps 2 else requestedSteps

        let warpFactor =
            if enterprise.WarpEngines < 0.0 && steps >= 2 then
                0.2
            else
                double steps / 8.0

        courseForVectorChecked firstDx firstDy
        |> Option.map (fun course -> course, warpFactor, steps)

let private energyForNavigation (observation: BotObservation) (course: int, warpFactor: double, steps: int) =
    let enterprise = observation.Enterprise
    let totalEnergy = enterprise.Energy + enterprise.ShieldEnergy

    if enterprise.Energy >= steps then
        Some(Navigate(course, warpFactor))
    elif enterprise.ShieldControl >= 0.0 && totalEnergy >= steps then
        let newShields = max 0 (enterprise.ShieldEnergy - (steps - enterprise.Energy))
        Some(SetShields newShields)
    else
        None

let private normalizeShields (observation: BotObservation) =
    let enterprise = observation.Enterprise
    let totalEnergy = enterprise.Energy + enterprise.ShieldEnergy
    let reserve = min 100 (max 10 (totalEnergy / 10))
    let desired = min (totalEnergy - reserve) (max 250 (totalEnergy / 2))

    if enterprise.IsDocked || enterprise.ShieldControl < 0.0 || totalEnergy < 300 then
        None
    elif enterprise.ShieldEnergy < desired then
        Some(SetShields desired)
    elif enterprise.Energy <= reserve && enterprise.ShieldEnergy > desired then
        Some(SetShields desired)
    else
        None

let private bestTorpedoShot (observation: BotObservation) =
    let occupied = occupiedCells observation
    let shipX, shipY = observation.Sector

    let candidates =
        observation.KlingonsHere
        |> List.choose (fun (targetX, targetY) ->
            let dx = targetX - shipX
            let dy = targetY - shipY
            let aligned = dx = 0 || dy = 0 || abs dx = abs dy

            if not aligned then
                None
            else
                let stepX = sign dx
                let stepY = sign dy
                let steps = max (abs dx) (abs dy)

                let intermediate =
                    [ for step in 1..(steps - 1) do
                          yield (shipX + stepX * step, shipY + stepY * step) ]

                if intermediate |> List.exists occupied.Contains then
                    None
                else
                    courseForVectorChecked stepX stepY
                    |> Option.map (fun course -> steps, course))
        |> List.sortBy fst

    candidates |> List.tryHead |> Option.map snd

let private chooseCombatAction observation memory =
    let enterprise = observation.Enterprise

    match normalizeShields observation with
    | Some action -> action, memory
    | None ->
        match bestTorpedoShot observation with
        | Some course when enterprise.Torpedoes > 0 && enterprise.PhotonTubes >= 0.0 ->
            FireTorpedoes course, memory
        | _ ->
            let totalEnergy = enterprise.Energy + enterprise.ShieldEnergy
            let reserve = min 100 (max 10 (totalEnergy / 10))

            if enterprise.PhaserControl >= 0.0 && (enterprise.IsDocked || enterprise.Energy > reserve) then
                let units =
                    if enterprise.IsDocked then
                        enterprise.Energy
                    else
                        max 1 (enterprise.Energy - reserve)

                FirePhasers units, memory
            else
                ShortRangeScan, memory

let private planExitAction observation deltaX deltaY =
    let blocked = occupiedCells observation
    let shipX, shipY = observation.Sector

    let goal =
        if deltaX > 0 then
            (fun (x, _) -> x = maxSectors - 1)
        elif deltaX < 0 then
            (fun (x, _) -> x = 0)
        elif deltaY > 0 then
            (fun (_, y) -> y = maxSectors - 1)
        else
            (fun (_, y) -> y = 0)

    findPath blocked observation.Sector goal
    |> Option.bind (fun path ->
        let last = List.last path
        let outside = (fst last + deltaX, snd last + deltaY)

        navigationFromPath observation (path @ [ outside ])
        |> Option.bind (energyForNavigation observation))

let private tryPlanQuadrantMove observation targetQuadrant =
    let currentX, currentY = observation.Quadrant
    let targetX, targetY = targetQuadrant

    if targetQuadrant = observation.Quadrant then
        None
    else
        let horizontal =
            if targetX > currentX then Some(1, 0)
            elif targetX < currentX then Some(-1, 0)
            else None

        let vertical =
            if targetY > currentY then Some(0, 1)
            elif targetY < currentY then Some(0, -1)
            else None

        let attempt direction =
            match direction with
            | Some(dx, dy) -> planExitAction observation dx dy
            | None -> None

        match attempt horizontal with
        | Some action -> Some action
        | None -> attempt vertical

let private tryPlanStarbaseMove observation =
    let targets = observation.StarbasesHere |> List.sortBy (fun position -> abs (fst position - fst observation.Sector) + abs (snd position - snd observation.Sector))

    let rec tryTargets remaining =
        match remaining with
        | [] -> None
        | (baseX, baseY) :: rest ->
            let adjacent =
                [ for dx in -1..1 do
                      for dy in -1..1 do
                          if dx <> 0 || dy <> 0 then
                              yield (baseX + dx, baseY + dy) ]
                |> List.filter insideBoard
                |> Set.ofList

            let blocked = occupiedCells observation

            match findPath blocked observation.Sector (fun position -> adjacent.Contains position && not (blocked.Contains position)) with
            | Some [ _ ] -> Some ShortRangeScan
            | Some path ->
                match navigationFromPath observation path with
                | Some navigation ->
                    match energyForNavigation observation navigation with
                    | Some action -> Some action
                    | None -> tryTargets rest
                | None -> tryTargets rest
            | None -> tryTargets rest

    tryTargets targets

let private nearestQuadrant (observation: BotObservation) predicate (known: Map<QuadrantId, QuadrantSummary>) =
    known
    |> Map.toList
    |> List.filter (fun (quadrant, summary) -> quadrant <> observation.Quadrant && predicate summary)
    |> List.map (fun (quadrant, summary) ->
        let distance = abs (fst quadrant - fst observation.Quadrant) + abs (snd quadrant - snd observation.Quadrant)
        distance, quadrant, summary)
    |> List.sortBy (fun (distance, (x, y), _) -> distance, x, y)
    |> List.tryHead

let private chooseMovementAction observation memory =
    let known = memory.KnownQuadrants
    let low = needsResupply observation
    let enterprise = observation.Enterprise

    let defensiveShields =
        if enterprise.IsDocked then
            None
        else
            match normalizeShields observation with
            | Some(SetShields desired)
                when desired < enterprise.ShieldEnergy
                     || not observation.KlingonsHere.IsEmpty
                     || not observation.ShortRangeSensorsOk ->
                Some(SetShields desired)
            | _ -> None

    let tryStarbaseHere =
        if low && not observation.StarbasesHere.IsEmpty then
            tryPlanStarbaseMove observation
        else
            None

    let tryKnownStarbase =
        if low then
            match nearestQuadrant observation (fun summary -> summary.Starbases > 0) known with
            | Some(_, target, _) -> tryPlanQuadrantMove observation target
            | None -> None
        else
            None

    let tryKnownKlingons =
        match nearestQuadrant observation (fun summary -> summary.Klingons > 0) known with
        | Some(_, target, _) -> tryPlanQuadrantMove observation target
        | None -> None

    let unvisited () =
        let visited = memory.VisitedQuadrants

        [ for x in quadrantRange do
              for y in quadrantRange do
                  if not (visited.Contains((x, y))) then
                      yield (x, y) ]
        |> List.sortBy (fun (x, y) -> abs (x - fst observation.Quadrant) + abs (y - snd observation.Quadrant), x, y)
        |> List.tryHead

    let tryExplore () =
        match unvisited () with
        | Some target -> tryPlanQuadrantMove observation target
        | None ->
            let alternatives = [ (1, 0); (-1, 0); (0, 1); (0, -1); (1, 1); (-1, 1); (1, -1); (-1, -1) ]
            alternatives |> List.tryPick (fun (dx, dy) -> planExitAction observation dx dy)

    let chosen =
        [ defensiveShields
          tryStarbaseHere
          tryKnownStarbase
          (if low then None else tryKnownKlingons)
          tryExplore () ]
        |> List.tryPick id
        |> Option.defaultValue ShortRangeScan

    chosen, memory

let chooseAction observation memory =
    let known =
        memory.KnownQuadrants
        |> Map.fold (fun accumulated quadrant summary -> accumulated |> Map.add quadrant summary) observation.AdjacentQuadrants

    let known =
        if observation.ShortRangeSensorsOk then
            known
            |> Map.add
                observation.Quadrant
                { Klingons = observation.KlingonsHere.Length
                  Starbases = observation.StarbasesHere.Length
                  Stars = observation.StarsHere.Length }
        else
            known

    let memory =
        { VisitedQuadrants = memory.VisitedQuadrants |> Set.add observation.Quadrant
          KnownQuadrants = known }

    let enterprise = observation.Enterprise
    let totalEnergy = enterprise.Energy + enterprise.ShieldEnergy
    let reserve = min 100 (max 10 (totalEnergy / 10))

    let canPhaserNow =
        enterprise.PhaserControl >= 0.0
        && (enterprise.IsDocked
            || enterprise.Energy > reserve
            || (normalizeShields observation).IsSome)

    if enterprise.IsDocked && hasAnyDamage enterprise then
        RequestRepair, memory
    elif
        not observation.KlingonsHere.IsEmpty
        && (canPhaserNow
            || (enterprise.Torpedoes > 0
                && enterprise.PhotonTubes >= 0.0
                && (bestTorpedoShot observation).IsSome))
    then
        chooseCombatAction observation memory
    else
        chooseMovementAction observation memory
