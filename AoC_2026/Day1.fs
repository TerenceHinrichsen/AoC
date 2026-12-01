module Day1

   open System.Linq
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

      sampleInput
      |> List.map (fun s -> s |> int)
      |> List.countBy id
      |> List.sortBy fst
      |> List.sortByDescending snd
      |> List.map fst
      |> fun l -> l[0] * l[1] * l[2]
      |> fun x -> printfn $"Part 1 sample: {x}"

      input
      |> List.map (fun s -> s |> int)
      |> List.countBy id
      |> List.sortBy fst
      |> List.sortByDescending snd
      |> List.map fst
      |> fun l -> l[0] * l[1] * l[2]
      |> fun x -> printfn $"Part 1 actual: {x}"

      sampleInput
      |> List.map (fun s -> s |> int)
      |> List.countBy id
      |> List.sortByDescending fst
      |> List.sortBy snd
      |> List.map fst
      |> fun l -> l[0] * l[1] * l[2]
      |> fun x -> printfn $"Part 2 sample: {x}"

      input
      |> List.map (fun s -> s |> int)
      |> List.countBy id
      |> List.sortByDescending fst
      |> List.sortBy snd
      |> List.map fst
      |> fun l -> l[0] * l[1] * l[2]
      |> fun x -> printfn $"Part 2 actual: {x}"
