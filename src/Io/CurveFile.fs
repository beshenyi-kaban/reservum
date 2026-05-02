namespace Reservum.Io

open System
open System.Globalization
open Reservum.Core
open Reservum.Actuarial

/// Loader for the EIOPA monthly risk-free rate publications. The published
/// CSV format has columns: tenor, spot_rate, optional volatility_adjustment.
/// The valuation date is encoded in the file name (e.g. `eiopa-eur-2025-12.csv`
/// is the rates as of the last business day of December 2025).
module CurveFile =

    let private parseDateFromName (path: string) : Date =
        let name = IO.Path.GetFileNameWithoutExtension(path)
        let parts = name.Split('-')
        // Expected pattern: eiopa-<ccy>-<yyyy>-<mm>
        let yy = int parts.[parts.Length - 2]
        let mm = int parts.[parts.Length - 1]
        Date(yy, mm, Date.daysInMonth yy mm)

    let load (path: string) : Discount.Curve =
        let _, rows = Csv.read path
        let tenors    = ResizeArray<float>()
        let rates     = ResizeArray<float>()
        let mutable va = 0.0
        for r in rows do
            if r.Length >= 2 then
                let t  = Double.Parse(r.[0], CultureInfo.InvariantCulture)
                let z  = Double.Parse(r.[1], CultureInfo.InvariantCulture)
                tenors.Add t
                rates.Add z
                if r.Length >= 3 && r.[2] <> "" then
                    va <- Double.Parse(r.[2], CultureInfo.InvariantCulture)

        { ValuationDate = parseDateFromName path
          Tenors        = tenors.ToArray()
          ZeroRates     = rates.ToArray()
          VolAdj        = va }
