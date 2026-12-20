module Klingon

open Domain
open System

[<Literal>]
let private symbol = "<K>"

[<Struct>]
type Klingon = {
    SectorId : SectorId
    ShieldStrength : int
    Symbol : string
}

let createKlingon (random: Random) sectorId =  {
    SectorId = sectorId; 
    ShieldStrength =  rollKlingonShieldStrength random
    Symbol = symbol
    }

let copyKlingon klingon = { 
    SectorId = klingon.SectorId; 
    ShieldStrength =  klingon.ShieldStrength 
    Symbol = klingon.Symbol
    }
