def deduceTrace (u d l r : Char) : Char :=
    let uDown  := ['|', '7', 'F'].contains u
    let dUp    := ['|', 'J', 'L'].contains d
    let lRight := ['-', 'L', 'F'].contains l
    let rLeft  := ['-', 'J', '7'].contains r

    let uNotDown  := ['#', '-', 'J', 'L'].contains u
    let dNotUp    := ['#', '-', '7', 'F'].contains d
    let lNotRight := ['#', '|', 'J', '7'].contains l
    let rNotLeft  := ['#', '|', 'L', 'F'].contains r

    if      (uDown  && dUp)    || (lNotRight && rNotLeft)  then '|'
    else if (lRight && rLeft)  || (uNotDown  && dNotUp)    then '-'
    else if (uDown  && lRight) || (dNotUp    && rNotLeft)  then 'J'
    else if (uDown  && rLeft)  || (dNotUp    && lNotRight) then 'L'
    else if (dUp    && lRight) || (uNotDown  && rNotLeft)  then '7'
    else if (dUp    && rLeft)  || (uNotDown  && lNotRight) then 'F'
    else                                                        '.'

def deduceBoard (board : Array (Array Char)) (len : Nat) : Array (Array Char) := Id.run do
    let mut board' := board
    let mut newTraces := 1

    while newTraces != 0 do
        newTraces := 0

        for y in [1 : len + 1] do
            for x in [1 : len + 1] do
                let t := board'[y]![x]!

                if t != '.' then continue

                let u := board'[y - 1]![x]!
                let d := board'[y + 1]![x]!
                let l := board'[y]![x - 1]!
                let r := board'[y]![x + 1]!

                let t' := deduceTrace u d l r

                if t' != '.' then
                    board' := board'.set! y <| board'[y]!.set! x t'
                    newTraces := newTraces + 1

    return board'

def processInput (input : Array String) (len : Nat) : Array (Array Char) :=
    #[Array.replicate (len + 2) '#']
    ++ input.map (#['#'] ++ ·.toList.toArray ++ #['#'])
    ++ #[Array.replicate (len + 2) '#']

def getμs : Char → Nat
    | '|' => 2 | '-' => 3 | 'F' => 5 | '7' => 7 | 'L' => 11 | 'J' => 13 | _ => 0

def main : IO Unit := do
    let input ← IO.FS.lines "input.txt"

    let len    := input[0]!.length
    let board  := processInput input len
    let board' := deduceBoard board len

    let mut sum := 0
    let mut tracesLeft := 0

    for y in [0 : len + 2] do
        IO.println (String.ofList board'[y]!.toList)

    for y in [1 : len + 1] do
        for x in [1 : len + 1] do
            sum := sum + (1 + (y - 1) + (x - 1) * 1000) * getμs board'[y]![x]!
            if board'[y]![x]! == '.' then tracesLeft := tracesLeft + 1

    IO.println sum
    IO.println tracesLeft
