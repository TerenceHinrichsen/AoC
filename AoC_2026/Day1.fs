module Day1

   open AdventOfCode
   open System

   let sampleInput = [ 
         "57"
         "57"
         "55"
         "57"
         "76"
         "78"
         "57"
         "45"
         "43"
         "78"
         "43"
         "76"
         "43"
         "78"
         "57"
         "45"
         "57"
         "76"
         "43"
         "43"
         "7"
   ]

   let input =
      TextFileReader.readFileContents "../../../Day1Input.txt"

   let run =
      printfn "Day 1"

      printfn "Part 1: sample "
      sampleInput
      |> printfn "%A"

      printfn "Part 1: actual "
      input
      |> List.length
      |> printfn "%A"
