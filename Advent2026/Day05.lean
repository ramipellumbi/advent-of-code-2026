import Std.Data.HashSet

namespace Advent2026.Day05

structure ValueOperation where
  value : Nat
  deriving Repr, DecidableEq

structure ReplaceValueOperation where
  fromValue : Nat
  toValue : Nat
  deriving Repr, DecidableEq

inductive Operation where
  | append : ValueOperation -> Operation
  | multiply : ValueOperation -> Operation
  | divide : ValueOperation -> Operation
  | replace : ReplaceValueOperation -> Operation
  | octal
  | remove
  deriving Repr, DecidableEq

instance : ToString ValueOperation  where
  toString v := s!"{v.value}"
instance : ToString ReplaceValueOperation  where
  toString v := s!"{v.fromValue} -> {v.toValue}"
instance : ToString Operation where
  toString
  |.append operation => "[" ++ toString operation ++ "]"
  |.multiply operation => "[*" ++ toString operation ++ "]"
  |.divide operation => "[/ " ++ toString operation ++ "]"
  |.replace operation => "[" ++ toString operation ++ "]"
  |.octal => "[oct]"
  |.remove => "[bksp]"

-- SDS 241 baby!
-- (n choose k) = (n - 1 choose k - 1) + (n - 1 choose k)
-- gives a clean recursive function for us here
/-- Select all sublists of size k from elements of list -/
def combinations {α : Type} (k : Nat) (list : List α) : List (List α) :=
  match k, list with
    | 0, _ => [[]]
    | _ + 1, [] => []
    | k + 1, x :: xs =>
      (combinations k xs).map (x :: ·) ++ combinations (k + 1) xs

/-- Repeat list n times -/
def repeatList {α : Type} (list : List α) (n : Nat) : List α :=
  match n with
    | 0 => []
    | n + 1 => list ++ repeatList list n

  /-- Extract the operation from the microwave button -/
def getOperation (input : String) : Operation :=
  let getOperationFromStringRepr (v : String) : Operation :=
    if v.startsWith "*" then
      Operation.multiply { value := v.replace "*" "" |>.toNat! }
    else if v.startsWith "/" then
      Operation.divide { value := v.replace "/" "" |>.toNat! }
    else if v.contains "->" then
      let values := v.split "->" |>.toStringList
      Operation.replace { fromValue := values[0]!.toNat!, toValue := values[1]!.toNat! }
    else if v == "oct" then
      Operation.octal
    else if v == "bksp" then
      Operation.remove
    else
      Operation.append { value := v.toNat! }
  input.replace "[" "" |>.replace "]" "" |> getOperationFromStringRepr

/-- Apply operation to the current value -/
def applyOp (current : Nat) (op: Operation) : Nat :=
  let value := toString current
  match op with
    |.remove => if value.length == 1 then 0 else value.take (value.length - 1) |>.copy |>.toNat!
    |.append v => if current = 0 then v.value else value ++ toString v.value |>.toNat!
    |.multiply v => current * v.value
    |.divide v => current / v.value
    |.replace v => value.replace (toString v.fromValue) (toString v.toValue) |>.toNat!
    |.octal =>
      let rec helper (n : Nat) : String :=
        if n < 8 then toString n
        else helper (n / 8) ++ toString (n % 8)
      helper current |>.toNat!

/-- Apply the operations starting from 0 -/
def applyOperations (ops : List Operation) : Nat :=
  ops.foldl (init := 0) fun acc v => applyOp acc v

def loadButtons (input : String) : List Operation :=
  input.trimAscii.split " " |>.toList |>.map toString |>.map getOperation

def loadActions (operations : List Operation) (MAX_PRESSES : Nat) : List (List Operation) :=
  let selectionCount := List.range' 1 MAX_PRESSES 1
  let expandedOperations := repeatList operations MAX_PRESSES
  selectionCount.flatMap fun k => combinations k expandedOperations |>.eraseDups

def part1 (input : String) : Nat :=
  let buttons := loadButtons  input
  let actions := loadActions buttons 3
  let seenNumbers := Std.HashSet.ofList (actions.map (applyOperations ·))
  seenNumbers.toList.foldl (· + ·) 0

-- I kept all part1 stuff the same as my initial approach because I thought it was clever (even if space wasteful)
-- It is far too slow for part2 which we do as a recursive breadth first search over a frontier set
-- passing in a max presses count of 3 here would produce part1
def reachable (operations : List Operation) (maxPresses : Nat) (limit : Option Nat := none)  : Std.HashSet Nat :=
  let rec go (press : Nat) (values : List Nat) (seen : Std.HashSet Nat) : Std.HashSet Nat :=
    match press, values, seen with
      | 0, _, seen => seen
      | _, [], seen => seen
      | press + 1, frontier, seen =>
        -- to take a step from here there are three cases
        -- 1. we have seen this value before in which case return next value and visited set as is
        -- 2. the value has exceeded our limit in which case return the path and visited set as is
        -- 3. neither of the above holds, so the value is new: add it to the next frontier
        --    (to be expanded on the following press) and to the visited set (so it is never added again)
        let step := fun ((next, seen) : List Nat × Std.HashSet Nat) (value : Nat) =>
          match limit with
            | some L => if (value >= L) || seen.contains value then (next, seen) else (value :: next, seen.insert value)
            | none => (value :: next, seen.insert value)
        let candidates := frontier.flatMap fun v => operations.map (applyOp v ·)
        let (next, seen) := candidates.foldl step ([], seen)
        go press next seen
  go maxPresses [0] (Std.HashSet.ofList [0])

def part2 (input : String) : Nat := Id.run do
  let buttons := loadButtons input
  let seenNumbers := reachable buttons buttons.length (some 10000)
  return seenNumbers.fold (· + ·) 0

end Advent2026.Day05
