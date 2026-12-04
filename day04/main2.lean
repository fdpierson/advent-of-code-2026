import Std.Data.HashMap
import Std.Data.Iterators

open Std (Iter)

def doesInstSizeOffWork (arr : Array Char) (size off : Nat) : Bool :=
  let is := Iter.repeat (· + size) off
  let ci := is.find? λ i => i>= arr.size || arr[i]! != '?'

  match ci with
  | none => true
  | some i =>
    if i >= arr.size then true else
      let is := Iter.repeat (· + size) i
      let c := arr[i]!
      let ci := is.find? (λ i => (i >= arr.size || (arr[i]! != c && arr[i]! != '?')))
      match ci with
        | none => true
        | some i => i >= arr.size

def doesInstSizeWork (arr : Array Char) (size : Nat) : Bool :=
  let is := Iter.repeat (· + 1) 0
  let off := is.find? (λ off => !(doesInstSizeOffWork arr size off) || off >= size)

  match off with
  | none => true
  | some off => off >= size

def getMinInsts (str : String) : Nat :=
  let arr := str.toList.toArray

  List.range' 1 str.length
    |>.find? (λ step => doesInstSizeWork arr step)
    |>.get!

def main : IO Unit := do
  let lines := (← IO.FS.lines "input.txt")

  IO.println <| lines.foldl (λ minInsts str => minInsts + getMinInsts str) 0
  IO.println <| getMinInsts (String.join lines.toList)
