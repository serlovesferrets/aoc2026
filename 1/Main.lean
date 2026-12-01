import Std
open Std

abbrev NumCounter := HashMap Nat Nat

partial def countNums : NumCounter → (List Nat) → NumCounter := fun
  | numCount, [] => numCount
  | numCount, hd :: tl => 
    let (hdCount, rest) := tl.partition (· = hd)
    let numCount := numCount.insert hd (hdCount.length + 1)
    numCount ∪ countNums numCount rest

def getProdByFreq (numCount : NumCounter) (reverse := false) : Nat := 
  numCount
  |>.toArray
  |>.mergeSort (fun x y => cond reverse (x.2 < y.2) (x.2 > y.2))
  |>.map Prod.fst
  |>.take 3
  |>.foldl Mul.mul 1

def solution₁ := getProdByFreq ∘ (countNums {})
def solution₂ := getProdByFreq (reverse := true) ∘ (countNums {})

def main : IO Unit := do
  let numbers ← (Array.toList ∘ Array.map String.toNat!) <$> IO.FS.lines "1/input.txt" 
  IO.println s!"Most frequent: {solution₁ numbers}"
  IO.println s!"Least frequent: {solution₂ numbers}"
