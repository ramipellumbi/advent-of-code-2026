namespace Advent2026.Day06

abbrev Graph := Array (Array Nat)
namespace Graph
def addEdge (g : Graph) (src dst : Nat) : Graph := g.modify src (·.push dst) |>.modify dst (·.push src)
def addEdges (g : Graph) (src : Nat) (dsts : List Nat) : Graph := dsts.foldl (init := g) fun acc d => acc.addEdge src d
end Graph

-- each index i represents node N. graph[i] is the neighbors of N
def buildGraph (inputs : List (List Nat)) : Graph :=
  let V := 1 + inputs.foldl (init := 0) fun m input => input.foldl max m
  inputs.foldl (init := Array.replicate V #[]) fun g row =>
    match row with
      | [] => g
      | src :: dsts => g.addEdges src dsts

-- Each index i is a list of nodes L where L[0] is the source node N and L[1:] are neighbors of N
def load (input : String) : List (List Nat) :=
  -- each row is an instruction set from-to1,to2,...
  let rows := input.trimAscii.split "\n" |>.map (·.toString) |>.toList
  -- want to map each row to a list of Nat where element at i=0 is the from number and elements at i>=1 are the to numbers
  rows.map fun row =>
    let s := row.split "-" |>.map (·.toString) |>.toList
    let src := s[0]!
    let dst := s[1]!.split "," |>.map (·.toString) |>.toList
    [src] ++ dst |>.map (·.toNat!)

-- each call will take the current frontier and pull its unseen neighbors into next and mark it seen
-- if next is empty then the current depth is the eccentricity otherwise recurse with depth + 1 up to fuel times
def bfsLayers (g : Graph) (fuel : Nat) (frontier : List Nat) (seen : Array Bool) (depth : Nat) : Nat :=
  match fuel, frontier, seen, depth with
    | 0, _, _, depth => depth
    | fuel + 1 , frontier, seen, depth =>
      let (next, seen) := frontier.foldl (init := ([], seen)) fun (next, seen) v =>
        g[v]!.foldl (init := (next, seen)) fun (next, seen) u =>
          if seen[u]! then (next, seen) else (u :: next, seen.set! u true)
      if next.isEmpty then depth else bfsLayers g fuel next seen (depth + 1)

-- the eccentricity of src node is the maximum shortest path from src to any other dst in the graph
def eccentricity (g : Graph) (src : Nat) := bfsLayers g g.size [src] ((Array.replicate g.size false).set! src true) 0

-- compute the center of the graph as the node with minimum eccentricity
def part1 (input : String) : Nat :=
  let g := buildGraph (load input)
  let vertices := (List.range g.size).filter fun v => !g[v]!.isEmpty
  let eccs := vertices.map (eccentricity g ·)
  match eccs.min? with
  | some v => vertices[eccs.idxOf v]!
  | none => 0

-- we want to find the path from 1, 2, or 3 to 2026
-- to do so we build the graph by placing 1, 2, and 3 at their coordinates (47, 30), (29, 59), and (56, 35), respectively
def part2 (_input : String) : Nat := 0

end Advent2026.Day06
