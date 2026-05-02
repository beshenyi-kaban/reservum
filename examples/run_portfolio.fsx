// dotnet fsi run_portfolio.fsx
//
// End-to-end example: load a portfolio, value it, write the results.

#r "../bin/Debug/net8.0/Reservum.dll"

open Reservum.Core
open Reservum.Actuarial
open Reservum.Risk
open Reservum.Io

let curve     = CurveFile.load "../data/eiopa-eur-2025-12.csv"
let mortality = MortalityFile.load "../data/iam2012-male.csv"
let policies  = ModelPoint.load   "../data/portfolio-sample.csv"

let assumptions =
    { Assumptions.Default with
        ValuationDate    = Date(2026, 1, 1)
        Curve            = curve
        Mortality        = mortality
        ExpenseInflation = 0.022
        HorizonYears     = 40 }

let result = Portfolio.value assumptions policies

printfn "Policies   : %d" result.PolicyCount
printfn "BEL        : %M" result.BestEstimate
printfn "Risk Margin: %M" result.RiskMargin
printfn "SCR (life) : %M" result.Scr
printfn "Technical Provisions = BEL + RM = %M"
            (result.BestEstimate + result.RiskMargin)

ResultWriter.write "../out/result.csv" result
Audit.record (System.Environment.UserName) "PORTFOLIO_VALUE"
             (sprintf "n=%d bel=%M" result.PolicyCount result.BestEstimate)
Audit.flush "../out/audit.log"
