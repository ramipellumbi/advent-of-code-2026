import Std.Data.HashMap

namespace Advent2026.Day01

def solver
  (input : String)
  (comparitor : Int -> Int -> Bool) : Nat :=
    (input.trimAscii.split "\n").toList.map String.Slice.toNat!
    |> fun input => input.foldl (init := ∅) (f := fun acc x =>
        acc.alter x fun
          | none => some 1
          | some n => some (n + 1)
      )
    |> fun (hashmap : Std.HashMap Nat Nat) => (hashmap.keysArray.qsort fun a b => comparitor hashmap[a]! hashmap[b]!).toList
    |> (·.take 3)
    |> (·.foldl (init := 1) fun acc x => acc * x)


def part1 (input : String) : Nat := solver input fun a b => a > b
def part2 (input : String) : Nat := solver input fun a b => a < b

end Advent2026.Day01
