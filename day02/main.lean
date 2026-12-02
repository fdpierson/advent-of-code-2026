import Std.Data.HashMap

open Std (HashMap)

structure State where
  prevChar : Char
  dist : Int

def posMap : HashMap Char Int := HashMap.ofList
  [('r',0), ('o',1), ('y',2), ('g',3), ('b',4), ('v',5)]

def posMap' := posMap.insert 'r' 6

def getDistFunc (state : State) (currChar : Char) : State :=
  let prevCharPos := posMap.get! state.prevChar
  let currCharPos := posMap.get! currChar
  let ΔDist := (currCharPos - prevCharPos) % 6
  let ΔDist' := if ΔDist == 0 then 6 else ΔDist

  { prevChar := currChar, dist := state.dist + ΔDist' }

def getDist (str : String) : Int :=
  str.foldl getDistFunc { prevChar := 'r', dist := 0 } |>.dist

def sortString (str : String) : String :=
  str.toList
  |>.toArray
  |>.qsort (λ a b => posMap'.get! a > posMap'.get! b)
  |>.toList
  |> String.ofList

def main : IO Unit := do
  let str := (← IO.FS.lines "input.txt")[0]!

  IO.println <| getDist str
  IO.println <| getDist <| sortString str
