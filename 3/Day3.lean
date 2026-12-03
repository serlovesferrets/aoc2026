import Std
import Init.Control.State

structure Point where
  x : Nat
  y : Nat
deriving Repr, BEq, Hashable

def point := Point.mk

abbrev Set := Std.HashSet

def gridSize := 140

def countSquares (points : Set Point) : StateM Nat Unit := do
  for p in points do
    let mut δ := 1
    while p.x + δ ≤ gridSize ∧ p.y + δ ≤ gridSize do
      let e1 := point (p.x + δ) p.y
      let e2 := point p.x (p.y + δ)
      let e3 := point (p.x + δ) (p.y + δ)

      if e1 ∈ points ∧ e2 ∈ points ∧ e3 ∈ points then
        modify (· + 1)

      δ := δ + 1

def main : IO Unit := do
  let coords ← (IO.FS.lines "3/input.txt").map fun xs =>
    xs.iter
    |>.map (List.zipIdx ∘ String.toList)
    |>.map (List.filterMap (fun (c, idx) => cond (c == '#') (some idx) none))
    |>.toList
    |>.zipIdx
    |>.map Prod.swap
    |>.map (fun (row, line) => line.map (fun col => (row, col)))
    |>.flatten
    |>.map (Function.uncurry point)
    |> Std.HashSet.ofList

  let (_, squaresCount) := Id.run (StateT.run (countSquares coords) 0)

  IO.println s!"The number of squares is {squaresCount}"
