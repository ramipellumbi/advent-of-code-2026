import Std.Data.HashSet

-- idfk man it works and speaks volumes to my inability to think through algorithms efficiently
-- as ai continues to suck the life out of my soul :)
namespace Advent2026.Day03

-- Represents the location of a tree
structure Point where
  x : Int
  y : Int
  deriving Repr, BEq, Hashable

-- Two points which can be made a square if a corresponding candidate Pair can be found
-- Has the invariant that |j| > |i| in that if i is at (x, y) then j is at (x' > x, y) [part 1] OR (x' > x, y' >= y) [part 2]
structure Pair where
  i : Point
  j : Point
  deriving Repr, BEq, Hashable

-- Once you have a pair of points you know what the corresponding vertices must be
-- So for every Pair of Point's {i := (x, y), j := (x' > x, j' >= x)} [which has distance D := |x - x'| + |y - y'|],
-- we check for the existence of Pair { i: = (x + (y'-y), y - (x'-x)), j := (x' + (y'-y), y' - (x'-x)) }
def Pair.next (p : Pair) : Pair :=
  {
    i := { x := p.i.x + (p.j.y - p.i.y), y := p.i.y - (p.j.x - p.i.x) },
    j := { x := p.j.x + (p.j.y - p.i.y), y := p.j.y - (p.j.x - p.i.x) }
  }

def getAllInitialPairs (points : List Point) (pairs : List Pair) : List Pair :=
  match points with
    | [] => []
    | point :: rest => rest.map (fun p => { i:= point, j := p}) ++ getAllInitialPairs rest pairs

def loadTreesAsPoints (input: String) : List Point :=
  -- each row of input is a string representing the map for that row and the row index
  -- e.g., (.#..., 0)
  let rows := input.trimAscii.toString.splitOn "\n" |>.zipIdx
  let processRow (row : String × Nat) : List Point :=
    let trees := row.fst.toList.zipIdx.filter fun s => s.fst.toString = "#"
    trees.map fun t => { x := row.snd, y := t.snd }
  rows.map processRow |>.flatten

def process (input : String) (pairFilter : Pair -> Bool) : Nat :=
  let points := loadTreesAsPoints input
  let pointsSet := Std.HashSet.ofList points
  let pairs := points |> (getAllInitialPairs · []) |>.filter pairFilter
  let rec getCount (pairs : List Pair) : Nat :=
    match pairs with
      | [] => 0
      | pair :: rest =>
          let matchingVertex := pair.next
          getCount rest +
            if pointsSet.contains matchingVertex.i && pointsSet.contains matchingVertex.j then
              1
            else
              0
  getCount pairs

def part1 (input : String) : Nat := process input fun pair => pair.j.x > pair.i.x && pair.j.y == pair.i.y
def part2 (input : String) : Nat := process input fun pair => pair.j.x > pair.i.x && pair.j.y >= pair.i.y


end Advent2026.Day03
