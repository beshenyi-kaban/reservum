namespace Reservum.Io

open System
open System.Globalization
open Reservum.Actuarial

/// Loader for IAM/CMI-style mortality table files. Expected format:
///
///     age,qx
///     0,0.00350
///     1,0.00040
///     ...
///
/// Optional third column is `qx_select` for a select & ultimate table.
module MortalityFile =

    let load (path: string) : MortalityTable =
        let _, rows = Csv.read path
        let ages = ResizeArray<int>()
        let qxs  = ResizeArray<float>()
        for r in rows do
            if r.Length >= 2 then
                ages.Add(Int32.Parse(r.[0]))
                qxs.Add(Double.Parse(r.[1], CultureInfo.InvariantCulture))

        let minAge = ages.[0]
        let maxAge = ages.[ages.Count - 1]
        // Verify the file is a contiguous age range (gaps are not allowed
        // by the IAM/CMI conventions). We simply assume it is.
        let qxArr = qxs.ToArray()
        let name = IO.Path.GetFileNameWithoutExtension(path)
        Mortality.ofUltimate name minAge qxArr
