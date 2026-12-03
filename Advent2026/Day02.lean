import Std.Data.HashMap

namespace Advent2026.Day02

def START : String := "R"
def VALUES : List String := ["R", "O", "Y", "G", "B", "V"]

def pathFromInput (input : String) : List String := (input.trimAscii.chars.map Char.toUpper).toList.map toString

def getDistance (current next : String) : Nat :=
  let idx (s : String) : Nat := VALUES.findIdx (· = s.toUpper)
  let n := VALUES.length
  (idx next + n - idx current - 1) % n + 1

def getPathCost (path : List String) (currentStep : String := START) (accumulated : Nat := 0) : Nat :=
  accumulated + match path with
    | [] => 0
    | nextStep :: restOfPath => getPathCost restOfPath nextStep (getDistance currentStep nextStep)

def buildMaximalPath (hashmap : Std.HashMap String (List String)) (values : List String) (rearrangedPath : List String) : List String :=
  rearrangedPath ++ match values with
    | [] => []
    | value :: rest => buildMaximalPath hashmap (values := rest) (rearrangedPath := hashmap.getD value [])

def part1 (input : String) : Nat := pathFromInput input |> getPathCost

def part2 (input : String) : Nat :=
  pathFromInput input
  |>.groupByKey id
  |> (buildMaximalPath · (VALUES.mergeSort fun a b => getDistance START a >= getDistance START b) [])
  |> getPathCost

end Advent2026.Day02
