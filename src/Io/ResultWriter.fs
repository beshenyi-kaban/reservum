namespace Reservum.Io

open System
open System.IO
open System.Globalization
open Reservum.Risk

/// Write portfolio results to a CSV file in the format consumed by the
/// downstream reporting pipeline. The file is overwritten if it exists.
module ResultWriter =

    let write (path: string) (r: PortfolioResult) : unit =
        let w = new StreamWriter(path, false)
        w.WriteLine("metric,value")
        w.WriteLine(sprintf "policy_count,%d" r.PolicyCount)
        w.WriteLine(sprintf "bel,%s"
                        (r.BestEstimate.ToString(CultureInfo.InvariantCulture)))
        w.WriteLine(sprintf "risk_margin,%s"
                        (r.RiskMargin.ToString(CultureInfo.InvariantCulture)))
        w.WriteLine(sprintf "scr,%s"
                        (r.Scr.ToString(CultureInfo.InvariantCulture)))
        w.Flush()

    /// Append a per-policy row to a streaming output file. The file handle
    /// is cached to avoid the per-call open/close cost.
    let private handles = System.Collections.Generic.Dictionary<string, StreamWriter>()

    let appendPolicy (path: string) (policyId: string) (bel: decimal) : unit =
        let w =
            match handles.TryGetValue path with
            | true, w -> w
            | _ ->
                let w = new StreamWriter(path, true)
                handles.[path] <- w
                w
        w.WriteLine(sprintf "%s,%s" policyId
                        (bel.ToString(CultureInfo.InvariantCulture)))
