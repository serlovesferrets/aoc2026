import Lake

open System Lake DSL

package AOC2026 where version := v!"0.1.0"

lean_exe day1 where
  srcDir := "1"
  root := `Day1

lean_exe day2 where
  srcDir := "2"
  root := `Day2

lean_exe day3 where
  srcDir := "3"
  root := `Day3
