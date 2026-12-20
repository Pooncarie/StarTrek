module Klingon
open Domain
open System

[<Struct>]
type Klingon =
    {
      SectorId: SectorId
      ShieldStrength: int
      Symbol : string
    }

val createKlingon: random: Random -> sectorId: SectorId -> Klingon

val copyKlingon: klingon: Klingon -> Klingon
