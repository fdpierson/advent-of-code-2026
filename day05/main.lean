def pressButtons (str : String) : List String :=
  let fns :=
    [λ x => x,
     λ x => if x == "0" then "1" else x ++ "1",
     λ x => if x == "0" then "8" else x ++ "8",
     λ x => toString (x.toNat! * 6),
     λ x => toString (x.toNat! * 7),
     λ x => toString (x.toNat! / 3),
     λ x => x.replace "0" "5",
     λ x => x.replace "1" "9",
     λ x => String.ofList (Nat.toDigits 8 x.toNat!),
     λ x => if x.length > 1 then (x.dropEnd 1).copy else "0"]

  fns.map (λ f => f str)

def main : IO Unit := do
  let sum := pressButtons "0"
    |>.flatMap (pressButtons ·)
    |>.flatMap (pressButtons ·)
    |>.eraseDups
    |>.map (·.toNat!)
    |>.foldl (· + ·) 0

  IO.println sum
