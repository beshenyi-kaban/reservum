# Reservum

A library for life-insurance liability projection and Solvency II / IFRS 17
reserve calculation, written in F#.

Reservum projects deterministic policy-level cash flows for term, whole-life,
endowment and unit-linked products, discounts them on a risk-free curve with
volatility adjustment, and aggregates portfolio-level Best Estimate
Liabilities (BEL), Risk Margin (RM) and Solvency Capital Requirement (SCR)
under the EIOPA standard formula.

## Modules

- `Reservum.Core` — date arithmetic, day-count conventions, money types.
- `Reservum.Actuarial` — mortality tables (qx), select/ultimate, improvement
  scales, commutation functions, annuity/assurance present values.
- `Reservum.Actuarial.Discount` — risk-free curve construction, spot/forward
  rates, discount-factor bootstrap, volatility adjustment.
- `Reservum.Actuarial.CashFlow` — model-point projection: premium income,
  death/maturity/surrender benefits, expenses, charges, fund accumulation.
- `Reservum.Risk` — Best Estimate Liability, Risk Margin (cost-of-capital),
  SCR sub-module aggregation with EIOPA correlation matrices.
- `Reservum.Io` — model-point CSV files, mortality table loaders (CMI, IAM),
  discount curve files (EIOPA monthly publication format), result writers.

## Quick start

```fsharp
open Reservum

let curve   = Io.CurveFile.load "eiopa-eur-2025-12.csv"
let table   = Io.MortalityFile.load "iam2012-male.csv"
let policies = Io.ModelPoint.load "portfolio.csv"

let assumptions =
    { Reservum.Risk.Assumptions.Default with
        ValuationDate = Date(2026, 3, 31)
        Curve         = curve
        Mortality     = table
        ExpenseInflation = 0.022 }

let result = Risk.Portfolio.value assumptions policies
printfn "BEL  = %M" result.BestEstimate
printfn "RM   = %M" result.RiskMargin
printfn "SCR  = %M" result.Scr
```

## Build

```
dotnet build
dotnet test
```

Targets `net8.0`. No native dependencies.

## Status

Used in production at two mid-size European life insurers since 2023.
The mortality/CMI table set ships only the public IAM-2012 and CMI-2021
calibrations; proprietary tables are loaded via `Io.MortalityFile.load`.

## License

MIT.
