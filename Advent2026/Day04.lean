namespace Advent2026.Day04

def ERRORCODE : String := "?"
def OPTIONS : List String := ["r", "o", "y", "g", "b", "v"]

abbrev Code := String
abbrev Barcode := List Code

/-- Produce a sublist of list at all valid indices -/
def getElementsAtIndices {α : Type} (list : List α) (indices : List Nat) : List α := indices.filterMap (fun index => list[index]?)
/-- Check if all non error code elements of the barcode are the same -/
def allElementsTheSame (barcode : Barcode) : Bool :=
  match barcode.filter (· != ERRORCODE) with
    | [] => true
    | code :: rest => rest.all (· == code)

def loadData (input : String) : List Barcode 
  := input.trimAscii.toString.splitOn "\n" |>.map (·.chars.toList.map toString)
/-- Produce the indices to check for equality as i + INSTRUCTION_COUNT, i + 2*INSTRUCTION_COUNT, ... such that the maximum index is BARCODE_LENGTH - 1 -/
def getCheckPoints (i INSTRUCTION_COUNT BARCODE_LENGTH : Nat) : List Nat := 
  List.range' i BARCODE_LENGTH INSTRUCTION_COUNT |>.filter (· <= BARCODE_LENGTH - 1)
/-- Check if the code at index i is periodic with period INSTRUCTION_COUNT -/
def checkInstructionCountForCode (barcode : Barcode) (i INSTRUCTION_COUNT : Nat) :  Bool :=
  allElementsTheSame (getElementsAtIndices barcode (getCheckPoints i INSTRUCTION_COUNT barcode.length))

/-- For a fixed period, check if all indices of barcode are periodic with that period -/
def processIndices (barcode : Barcode) (indices : List Nat) (INSTRUCTION_COUNT : Nat) : Bool :=
  match indices with
    | [] => true
    | index :: rest => checkInstructionCountForCode barcode index INSTRUCTION_COUNT && processIndices barcode rest INSTRUCTION_COUNT

/-- For each possible candidate period, check if all indices of barcode are periodic with that period -/
def processCandidates (barcode : Barcode) (candidates indices : List Nat) : Nat :=
  match candidates with
    | [] => 0
    | candidate :: rest => 
      if processIndices barcode indices candidate then
        candidate
      else
        processCandidates barcode rest indices

/-- Returns the element from candidate that satisfies the shortest possible instruction set -/
def processCode (barcode: Barcode) : Nat := 
  let candidates := List.range' 1 (barcode.length + 1)
  let indices := List.range barcode.length
  processCandidates barcode candidates indices

/-- Processes every independent instruction adding up their minimum instruction counts -/
def processCodes (barcodes : List Barcode) : Nat := barcodes.foldl (init := 0) (· + processCode ·)

/-- For part 1 we treat each row as independent so we load all rows and process them independently adding up their instruction counts -/
def part1 (input : String) : Nat := loadData input |> processCodes
/-- For part 2 we treat the entire input as one large code and just process that code -/
def part2 (input : String) : Nat := loadData input |>.flatten |> processCode

end Advent2026.Day04
