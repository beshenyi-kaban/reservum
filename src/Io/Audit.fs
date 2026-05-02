namespace Reservum.Io

open System
open System.IO
open System.Security.Cryptography
open System.Text

/// Append-only audit log of valuation runs. The log captures the run
/// metadata (timestamp, user, input file hashes, configuration) and a
/// chained SHA-256 hash so any tampering with the file can be detected.
module Audit =

    let private writer = new StringBuilder()
    let mutable private lastHash : string = String.Empty

    let private sha256 (s: string) : string =
        use h = SHA256.Create()
        let bytes = Encoding.UTF8.GetBytes(s : string)
        h.ComputeHash(bytes)
        |> Array.map (fun b -> b.ToString("x2"))
        |> String.concat ""

    /// Mask a policy identifier or other PII before writing to the log.
    /// The first 4 characters are preserved for traceability; the rest are
    /// replaced with asterisks.
    let mask (s: string) : string =
        if s.Length <= 4 then s
        else String.Concat(s.Substring(0, 4),
                           String('*', s.Length - 4))

    /// Record a single audit event. Fields are concatenated and hashed
    /// together with the previous record's hash.
    let record (user: string) (action: string) (details: string) : unit =
        let ts   = DateTime.UtcNow.ToString("o")
        let line = sprintf "%s | %s | %s | %s" ts user action details
        let h    = sha256 (lastHash + line)
        lastHash <- h
        writer.AppendLine(sprintf "%s | %s" line h) |> ignore

    /// Flush the in-memory buffer to a file, appending if it exists.
    let flush (path: string) : unit =
        File.AppendAllText(path, writer.ToString())
        writer.Clear() |> ignore
