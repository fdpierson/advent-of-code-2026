import Std.Data.HashMap

open Std (HashMap)

inductive InstType where
  | At
  | Between
  | From
  | None
deriving Inhabited, Repr

structure Point where
  x : Int
  y : Int
deriving Inhabited, Repr

structure Inst where
  type : InstType
  p    : Point
  a    : String
  b    : String
deriving Inhabited, Repr

abbrev InstMap := HashMap String Inst

mutual
  partial def processAtInst (inst : Inst) : Point :=
    inst.p

  partial def processBetweenInst (map : InstMap) (inst : Inst) : Point :=
    let pa := processInst map inst.a
    let pb := processInst map inst.b
    { x := (pa.x + pb.x) / 2, y := (pa.y + pb.y) / 2 }

  partial def processFromInst (map : InstMap) (inst : Inst) : Point :=
    let p := processInst map inst.a
    { x := p.x + inst.p.x, y := p.y + inst.p.y }

  partial def processInst (map : InstMap) (name : String) : Point :=
    let inst := map.get! name
    match inst.type with
      | .At      => processAtInst inst
      | .Between => processBetweenInst map inst
      | .From    => processFromInst map inst
      | _        => panic! "This shouldn't happen"
end

def parseInt (str : String.Slice) : Int :=
  str.replace "+" "" |>.toInt!

def parseLine (map : InstMap) (line : String) : InstMap :=
  let tokens := line.split (λ c => Char.isWhitespace c || c == ',')
    |>.map (·.copy)
    |>.toList

  match tokens with
    | [name, "is", "at", px, py] =>
      map.insert name { type := InstType.At, p := { x := parseInt px, y := parseInt py }, a := "", b := "" }

    | [name, "is", "between", a, "and", b] =>
      map.insert name { type := InstType.Between, p := { x := 0, y := 0 }, a := a, b := b }

    | [name, "is", px, py, "from", a] =>
      map.insert name { type := InstType.From, p := { x := parseInt px, y := parseInt py }, a := a, b := "" }

    | _ => panic! "This shouldn't happen"

def main : IO Unit := do
  let lines ← IO.FS.lines "input.txt"
  let map := lines.foldl (parseLine · ·) ∅

  IO.println <| reprStr <| processInst map "SHOVEL"
