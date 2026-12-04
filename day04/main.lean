import Std.Data.HashMap

def processCharNats (list : List (Char × Nat)) : List Char :=
  list.map (λ (c, _) => c)
    |>.filter (· != '?')
    |>.eraseDups

def doesInstSizeWork (zipped : List (Char × Nat)) (size : Nat) : Bool :=
  zipped.groupByKey (λ (_, i) => i % size)
    |>.valuesArray
    |>.all λ x => (processCharNats x).length < 2

def getMinInsts (str : String) : Nat :=
  let zipped := str.toList.zipIdx

  List.range' 1 str.length
    |>.find? (λ step => doesInstSizeWork zipped step)
    |>.get!

def main : IO Unit := do
  let lines := (← IO.FS.lines "input.txt")

  IO.println <| lines.foldl (λ minInsts str => minInsts + getMinInsts str) 0
  IO.println <| getMinInsts (String.join lines.toList)
