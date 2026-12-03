import Std.Data.HashSet

open Std (HashSet)

structure Point where
  y : Int
  x : Int
deriving Inhabited, Ord, Repr

instance : LE Point := leOfOrd
instance : LT Point := ltOfOrd

structure Segment where
  ya : Int
  xa : Int
  yb : Int
  xb : Int
deriving BEq, Hashable, Inhabited, Ord, Repr

instance : LE Segment := leOfOrd
instance : LT Segment := ltOfOrd

namespace Segment

def dy (seg : Segment) : Int := seg.yb - seg.ya
def dx (seg : Segment) : Int := seg.xb - seg.xa

end Segment

def getRowPoints (row : String) (y : Int) : List Point :=
  row.toList.zipIdx.filterMap λ cx =>
    match cx with | (c, x) => if c = '#' then some {y := y, x := x} else none

def getPoints (map : List String) : List Point :=
  map.zipIdx.flatMap λ ry =>
    match ry with | (row, y) => getRowPoints row y

def getSegments (map : List String) : List Segment :=
  let pts := getPoints map

  pts.flatMap λ a => pts.filter (· > a)
    |>.map λ b => {ya := a.y, xa := a.x, yb := b.y, xb := b.x}

def getMatchingSegment (seg : Segment) : Segment :=
  {ya := seg.ya + seg.dx, xa := seg.xa - seg.dy,
   yb := seg.yb + seg.dx, xb := seg.xb - seg.dy : Segment}

def getNumSquares (map : List String) : Nat :=
  let segList := getSegments map
  let segSet := HashSet.ofList segList

  (segList.countP λ seg => segSet.contains <| getMatchingSegment seg) / 2

def main : IO Unit := do
  IO.println <| getNumSquares (← IO.FS.lines "input.txt").toList
