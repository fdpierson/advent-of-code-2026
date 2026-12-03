import Std.Data.HashSet

open Std (HashSet)

structure Segment where
  a : Nat
  b : Nat
  row : Nat
deriving BEq, Hashable

namespace Segment

def length (seg : Segment) : Nat :=
  seg.b - seg.a

end Segment

def getRowSegments (row : Nat) (str : String) : List Segment :=
  let ids := List.mapIdx (λ i c => if c = '#' then i + 1 else 0) str.toList
    |>.filter (· ≠ 0)

  ids.flatMap λ a => ids.filter (a < ·)
    |>.map λ b => {a := a, b := b, row := row}

def getNumSquares (map : List String) : Nat :=
  let segList := (List.mapIdx getRowSegments map).flatten
  let segSet := HashSet.ofList segList

  segList.countP λ seg => segSet.contains {seg with row := seg.row + seg.length}  

def main : IO Unit := do
  let numSquares := getNumSquares (← IO.FS.lines "input.txt").toList

  IO.println numSquares
