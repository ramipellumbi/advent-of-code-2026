import Advent2026

structure Solver where
  {α β : Type}
  [toStringα : ToString α]
  [toStringβ : ToString β]
  part1 : String → α
  part2 : String → β

def Solver.run (solver : Solver) (input : String) : String × String :=
  have := solver.toStringα
  have := solver.toStringβ
  (toString (solver.part1 input), toString (solver.part2 input))

def solvers : List (Nat × Solver) :=
  [
    (1, ⟨Advent2026.Day01.part1, Advent2026.Day01.part2⟩),
    (2, ⟨Advent2026.Day02.part1, Advent2026.Day02.part2⟩),
    (3, ⟨Advent2026.Day03.part1, Advent2026.Day03.part2⟩),
    (4, ⟨Advent2026.Day04.part1, Advent2026.Day04.part2⟩),
    (5, ⟨Advent2026.Day05.part1, Advent2026.Day05.part2⟩),
    (6, ⟨Advent2026.Day06.part1, Advent2026.Day06.part2⟩),
  ]

def pad (n : Nat) : String :=
  if n < 10 then s!"0{n}" else toString n

/-- Usage: `lake exe advent2026 [day] [input-file]` -/
def main (args : List String) : IO UInt32 := do
  let day := (args[0]? >>= String.toNat?).getD 1
  match solvers.lookup day with
  | none =>
    IO.eprintln s!"Day {day} is not implemented"
    return 1
  | some solver =>
    let path : System.FilePath := ⟨args[1]?.getD s!"inputs/day{pad day}.txt"⟩
    if !(← path.pathExists) then
      IO.eprintln s!"Input file not found: {path}"
      return 1
    let input ← IO.FS.readFile path
    let (answer1, answer2) := solver.run input
    IO.println s!"Day {day}, part 1: {answer1}"
    IO.println s!"Day {day}, part 2: {answer2}"
    return 0
