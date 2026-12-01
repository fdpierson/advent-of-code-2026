import Std.Data.HashMap

open Std (HashMap)

def getFreqs : List Nat → HashMap Nat Nat
  | [] => ∅
  | n :: ns =>
    (getFreqs ns).alter n λ
    | none => some 1
    | some x => some (x + 1)

def sortByFreq (ns : List Nat) : List Nat :=
  getFreqs ns
  |>.toArray
  |>.qsort (·.2 < ·.2)
  |>.map (·.1)
  |>.toList

def multiplyFirstThree (ns : List Nat) : Nat :=
  ns.take 3
  |>.foldl (· * ·) 1

def main : IO Unit := do
  let sorted := (← IO.FS.lines "input.txt")
  |>.toList
  |>.map String.toNat!
  |> sortByFreq

  IO.println <| multiplyFirstThree sorted.reverse
  IO.println <| multiplyFirstThree sorted
