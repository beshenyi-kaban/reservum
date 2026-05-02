// Smoke tests for the projection / valuation pipeline.
//
// These are run as part of CI via `dotnet fsi Tests.fsx`. They are not
// exhaustive — see the docs/validation/ folder for the full reconciliation
// suite against the EIOPA reference cases.

#r "../bin/Debug/net8.0/Reservum.dll"

open Reservum.Core
open Reservum.Actuarial
open Reservum.Risk

let approx (a: float) (b: float) (tol: float) : bool =
    abs (a - b) < tol

let mutable failed = 0
let assertTrue name b =
    if not b then
        printfn "FAIL  %s" name
        failed <- failed + 1
    else
        printfn "ok    %s" name

// --- Date arithmetic
assertTrue "addMonths Jan31->Feb28"
    (let d = Date.addMonths 1 (Date(2025, 1, 31)) in
     d.Year = 2025 && d.Month = 2 && d.Day = 28)

assertTrue "leap 2024"  (Date.isLeap 2024)
assertTrue "leap 2100"  (not (Date.isLeap 2100))
assertTrue "leap 2000"  (Date.isLeap 2000)

// --- Day count
assertTrue "act365 1y"
    (approx (DayCount.yearFraction Act365F (Date(2025,1,1)) (Date(2026,1,1)))
            1.0 1e-6)

// --- Mortality
let qxv = [| 0.001; 0.002; 0.003; 0.004 |]
let tab = Mortality.ofUltimate "TEST" 30 qxv
assertTrue "qx clamp low"  (Mortality.qx tab 25 = 0.001)
assertTrue "qx clamp high" (Mortality.qx tab 50 = 0.004)

// --- Discount
let curve =
    { Discount.ValuationDate = Date(2026, 1, 1)
      Tenors    = [| 1.0; 5.0; 10.0; 20.0 |]
      ZeroRates = [| 0.03; 0.034; 0.035; 0.036 |]
      VolAdj    = 0.0 }
assertTrue "df at 0 = 1"     (Discount.factor curve 0.0 = 1.0)
assertTrue "df monotone"
    (Discount.factor curve 5.0 > Discount.factor curve 10.0)

if failed > 0 then
    printfn "\n%d test(s) failed" failed
    exit 1
else
    printfn "\nAll tests passed."
