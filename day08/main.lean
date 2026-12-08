def getSubstr (str : String) (s l : Nat) : String :=
  str.extract (str.pos? ⟨s - 1⟩).get! (str.pos? ⟨s + l - 1⟩).get!

partial def step (str : String) (n len : Nat) : String :=
  let str' := str ++ (getSubstr str n n |>.toList.reverse |> String.ofList)
  if str'.length >= len then str' else step str' (n + 1) len

def getField (str : String) : String :=
  str.split Char.isWhitespace |>.map (·.copy) |>.toList |>.getLast!

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"

  let seed  := getField lines[0]!
  let start := getField lines[1]! |>.toNat!
  let len   := getField lines[2]! |>.toNat!

  let str := step seed 1 (start + len)

  IO.println <| getSubstr str start len
