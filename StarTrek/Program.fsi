module Program
open Domain
open Enterprise
open State
open Quadrant

val printList: list: string list -> unit

val getEfficiencyRating: state: State -> double

val getEndOfGameText: state: State -> string list

val hasFatalEnergyState: state: State -> bool

val startGameText: state: State -> newState: State -> string list

val endOfGame: state: State -> State

val checkForFatalErrors: state: State -> State

val resolveTurnEnd: state: State -> State

val shortRangeScan: state: State -> State

val changeQuadrant: random: System.Random -> state: State -> int * int -> State

val moveKlingons: random: System.Random -> quadrant: Quadrant -> unit

val startGame: random: System.Random -> state: State -> State

val getCourse: unit -> double option

val getWarp: state: State -> (int * double) option

val useShieldEnergy: state: State -> warpSpeed: int -> State

val navigateQuadrant: random: System.Random -> state: State -> x: int -> y: int -> warpFactor: double -> State

val getDecimalPart: num: double -> double

val normaliseCourse: course: double -> double option

val getCourseVector: directions: int array2d -> course: double -> double * double

val getCondition: state: State -> Condition

val refreshCondition: state: State -> State

val updateDocking: state: State -> State

val klingonsShooting: random: System.Random -> state: State -> State

val navigateSector: random: System.Random -> state: State -> course: double -> warpSpeed: int -> State

val repairDamagedDevices: warpFactor: double -> enterprise: Enterprise -> Enterprise

val navigate: random: System.Random -> state: State -> State

val longRangeScan: state: State -> State

val private getKlingonsDestroyed: random: System.Random -> state: State -> quadrant: Quadrant ->  energy: double -> int

val firePhasers: random: System.Random -> state: State -> State

val photonTorpedoes: random: System.Random -> state: State -> State

val shieldControl: state: State -> State

val damageControl: state: State -> State

val mainLoop: random: System.Random -> State
