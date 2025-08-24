module Shared
open System.IO

let prepareInput path = 
    path 
    |> File.ReadAllLines   
    |> Seq.map(fun x -> x.ToCharArray() |> Seq.toList)
    |> Seq.toList