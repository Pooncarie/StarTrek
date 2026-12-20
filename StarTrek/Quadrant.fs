module Quadrant

open Domain
open Sector
open System

type Quadrant =
    {
      Starbases: int
      Stars: int
      Klingons: int
      QuadrantId: QuadrantId
      Sectors: Sector array2d
    }

let createQuadrant (random: Random) x y =

    let klingonCount =
        match random.NextDouble() with
            | x when x > 0.98 -> 3
            | x when x > 0.95 -> 2
            | x when x > 0.80 -> 1
            | _ -> 0

    let starBaseCount =
        match random.NextDouble() with
            | x when x > 0.96 -> 1
            | _ -> 0

    let starCount =
        int  (random.NextDouble() * 7.98 + 1.01)

    let quadrant = {
        Quadrant.Starbases = starBaseCount
        Stars = starCount
        Klingons = klingonCount
        QuadrantId = (x, y)
        Sectors = Array2D.init maxSectors maxSectors (fun i j -> createEmptySpace (i, j))
    }

    quadrant


let clearSectors quadrant = 
    quadrant.Sectors |> Array2D.iteri(fun i j sector -> 
        match sector with
        | EmptySpace _ -> ()
        | _ -> quadrant.Sectors[i, j] <- createEmptySpace (i,j)

    )

let clearKlingonSectors quadrant = 
    quadrant.Sectors |> Array2D.iteri(fun i j sector -> 
        match sector with
        | Klingon k -> quadrant.Sectors[i, j] <- createEmptySpace (i,j)
        | _ -> ()
    )

let clearEnterpriseSectors quadrant = 
    quadrant.Sectors |> Array2D.iteri(fun i j sector -> 
        match sector with
        | Enterprise _ -> quadrant.Sectors[i, j] <- createEmptySpace (i,j)
        | _ -> ()
    )
