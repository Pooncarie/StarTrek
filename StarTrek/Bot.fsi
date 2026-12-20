module Bot

open Domain
open Enterprise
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

val emptyMemory: BotMemory

val observe: state: State -> BotObservation

val chooseAction: observation: BotObservation -> memory: BotMemory -> BotAction * BotMemory
