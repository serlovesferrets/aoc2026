inductive Colors where 
  | orange : Colors
  | yellow : Colors
  | green : Colors
  | blue : Colors
  | violet : Colors
  | red : Colors
  deriving BEq, Ord, Repr

open Colors 

def Colors.ofChar? : Char → Option Colors := fun
  | 'r' => red
  | 'o' => orange
  | 'y' => yellow
  | 'g' => green
  | 'b' => blue
  | 'v' => violet
  | _ => none

def Colors.next := fun
  | red => orange
  | orange => yellow
  | yellow => green
  | green => blue
  | blue => violet
  | violet => red

partial def Colors.distance (self : Colors) (color : Colors) (count := 1) : Nat := 
  cond (self.next == color)
    count
    (self.next.distance color count + 1)

def countSteps : List Colors → Nat := 
  let reducer := (fun (c1, totalDist) c2 => (c2, totalDist + c1.distance c2))
  Prod.snd ∘ List.foldl reducer (red, 0)

def main : IO Unit := do
  let commands <- (List.filterMap Colors.ofChar? ∘ String.toList) <$> IO.FS.readFile "2/input.txt"
  let dist := countSteps commands

  IO.println s!"The total distance is: {dist}"

  let bestOrder := commands.mergeSort (fun c1 c2 => compare c1 c2 |>.isGT)
  let bestDist := countSteps bestOrder

  IO.println s!"The highest distance is: {bestDist}"
