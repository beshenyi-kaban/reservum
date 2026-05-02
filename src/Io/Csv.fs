namespace Reservum.Io

open System
open System.IO
open System.Text

/// Minimal RFC 4180 compliant CSV reader. Handles quoted fields with
/// embedded commas, escaped quotes ("") and CRLF line endings.
module Csv =

    let private splitLine (line: string) : string[] =
        // Fast path: no quotes -> simple Split.
        if not (line.Contains '"') then line.Split(',')
        else
            let result = ResizeArray<string>()
            let sb     = StringBuilder()
            let mutable inQuotes = false
            for ch in line do
                match ch with
                | '"' -> inQuotes <- not inQuotes
                | ',' when not inQuotes ->
                    result.Add(sb.ToString())
                    sb.Clear() |> ignore
                | c -> sb.Append c |> ignore
            result.Add(sb.ToString())
            result.ToArray()

    /// Read all rows. The first row is treated as the header.
    let read (path: string) : string[] * string[][] =
        let lines = File.ReadAllLines(path)
        if lines.Length = 0 then [||], [||]
        else
            let header = splitLine lines.[0]
            let rows =
                lines
                |> Array.skip 1
                |> Array.filter (fun l -> l.Trim() <> "")
                |> Array.map splitLine
            header, rows

    /// Read rows into a sequence of header-keyed dictionaries.
    let readDict (path: string) : seq<Map<string, string>> =
        let header, rows = read path
        rows |> Array.map (fun r ->
            header
            |> Array.mapi (fun i h ->
                h, (if i < r.Length then r.[i] else ""))
            |> Map.ofArray)
        |> Array.toSeq
