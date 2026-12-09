def getSubstr (str : String) (s l : Nat) : String :=
  str.extract (str.pos? ⟨s - 1⟩).get! (str.pos? ⟨s + l - 1⟩).get!

def reverse (str : String) : String :=
  str.toList.reverse |> String.ofList

partial def step (str : String) (n len : Nat) : String :=
  let str' := str ++ (getSubstr str n n |> reverse)
  if str'.length >= len then str' else step str' (n + 1) len

def getField (str : String) : String :=
  str.split Char.isWhitespace |>.map (·.copy) |>.toList |>.getLast!

-- Should always be 14142136 for any AoC input
def getNumSteps (len : Nat) : Nat :=
  let steps := (Float.sqrt (8 * len.toFloat + 1) - 1) / 2
  steps.ceil.toUInt64.toNat

def getTriNum (n : Nat) : Nat :=
  n * (n + 1) / 2

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"

  let seed  := getField lines[0]!
  let start := getField lines[1]! |>.toNat!
  let len   := getField lines[2]! |>.toNat!

  let numSteps := getNumSteps (10^14 + start + len - seed.length)
  let str      := step seed 1 (numSteps * 2)
  let ΔL       := seed.length + getTriNum numSteps - (10^14 + start)

  IO.println <| getSubstr str (numSteps + ΔL - len + 1) len |> reverse
