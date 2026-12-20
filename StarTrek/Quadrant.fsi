module Quadrant

open Domain
open Sector

type Quadrant =
    {
      Starbases: int
      Stars: int
      Klingons: int
      QuadrantId: QuadrantId
      Sectors: Sector array2d
    }

val createQuadrant: random: System.Random -> x: int -> y: int -> Quadrant
val clearSectors: quadrant: Quadrant -> unit
val clearKlingonSectors: quadrant: Quadrant -> unit 
val clearEnterpriseSectors: quadrant: Quadrant -> unit