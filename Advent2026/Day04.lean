namespace Advent2026.Day04

def ERRORCODE : String := "?"
def OPTIONS : List String := ["r", "o", "y", "g", "b", "v"]

abbrev Code := String × Nat
abbrev Barcode := List Code

def getElementsAtIndices (barcode : Barcode) (indices : List Nat) : Barcode := indices.filterMap (fun index => barcode[index]?)
def allElementsTheSame (barcode : Barcode) : Bool :=
  match barcode.filter (·.fst != ERRORCODE) with
    | [] => true
    | code :: rest => rest.all (·.fst == code.fst)

def loadData (input : String) : List Barcode 
  := input.trimAscii.toString.splitOn "\n" |>.map (·.chars.toList.map toString |>.zipIdx)
def getCheckPoints (i INSTRUCTION_COUNT BARCODE_LENGTH : Nat) : List Nat := 
  List.range' i BARCODE_LENGTH INSTRUCTION_COUNT |>.filter (· <= BARCODE_LENGTH - 1)
def checkInstructionCountForCode (barcode : Barcode) (i INSTRUCTION_COUNT : Nat) :  Bool :=
  allElementsTheSame (getElementsAtIndices barcode (getCheckPoints i INSTRUCTION_COUNT barcode.length))

def processIndices (barcode : Barcode) (indices : List Nat) (INSTRUCTION_COUNT : Nat) : Bool :=
  match indices with
    | [] => true
    | index :: rest => checkInstructionCountForCode barcode index INSTRUCTION_COUNT && processIndices barcode rest INSTRUCTION_COUNT

def processCandidates (barcode : Barcode) (candidates indices : List Nat) : Nat :=
  match candidates with
    | [] => 0
    | candidate :: rest => 
      if processIndices barcode indices candidate then
        candidate
      else
        processCandidates barcode rest indices

def processCode (barcode: Barcode) : Nat := 
  let candidates := List.range' 1 (barcode.length + 1)
  let indices := List.range barcode.length
  processCandidates barcode candidates indices

def processCodes (barcodes : List Barcode) : Nat := barcodes.foldl (init := 0) (· + processCode ·)

def part1 (input : String) : Nat := loadData input |> processCodes
def part2 (input : String) : Nat := loadData input |>.flatten |> processCode

end Advent2026.Day04
