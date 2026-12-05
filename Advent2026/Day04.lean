namespace Advent2026.Day04

-- processCode on each row is:
-- 3
-- 2
-- 5
-- 4
-- 1
-- 1
def INPUT : String := "rgbrgbrgbr
?rv
o??v???y
??bg?v??
??b?????
???"
def OPTIONS : List String := ["r", "o", "y", "g", "b", "v"]

def loadData (input : String) : List (List String) := input.trimAscii.toString.splitOn "\n" |>.map (·.chars.toList.map toString)

def processCode (barcode: List String) : Nat := 0
def processCodes (barcodes : List (List String)) : Nat := barcodes.foldl (init := 0) (· + processCode ·)

def part1 (input : String) : Nat := loadData input |> processCodes
def part2 (_input : String) : Nat := 0

#eval loadData INPUT

end Advent2026.Day04
