namespace Reservum.Io

open System
open System.Globalization
open Reservum.Core
open Reservum.Actuarial

/// Model-point file loader. Expected columns (header names case-insensitive):
///
///     policy_id,product,issue_date,dob,sex,term_years,sum_assured,
///     annual_premium,payment_mode,fund_value,surrender_penalty,
///     surrender_penalty_years,lapse_rate,maintenance_expense
///
/// Dates are ISO-8601 (yyyy-MM-dd); decimals use a dot as the separator.
module ModelPoint =

    let private toProduct = function
        | "TERM"          -> Term
        | "WHOLELIFE"     -> WholeLife
        | "ENDOWMENT"     -> Endowment
        | "UL"            -> UnitLinked
        | "ANNUITY"       -> Annuity
        | s -> failwithf "Unknown product: %s" s

    let private toMode = function
        | "A"  -> Annual
        | "S"  -> SemiAnnual
        | "Q"  -> Quarterly
        | "M"  -> Monthly
        | "SP" -> SinglePremium
        | s -> failwithf "Unknown payment mode: %s" s

    let private toSex = function
        | "M" | "MALE"   -> Male
        | "F" | "FEMALE" -> Female
        | _              -> Unisex

    let load (path: string) : Policy[] =
        let rows = Csv.readDict path |> Seq.toArray
        rows |> Array.map (fun r ->
            let g k = Map.find k r
            let dec k = Decimal.Parse(g k, CultureInfo.InvariantCulture)
            let f k   = Double.Parse(g k, CultureInfo.InvariantCulture)
            let i k   = Int32.Parse(g k)
            let d k   = Date.parseIso (g k)
            { PolicyId         = g "policy_id"
              Product          = (g "product").ToUpper() |> toProduct
              IssueDate        = d "issue_date"
              ValuationDate    = DateTime.Today |> fun dt -> Date(dt.Year, dt.Month, dt.Day)
              Sex              = (g "sex").ToUpper() |> toSex
              DateOfBirth      = d "dob"
              TermYears        = i "term_years"
              SumAssured       = dec "sum_assured"
              AnnualPremium    = dec "annual_premium"
              PaymentMode      = (g "payment_mode").ToUpper() |> toMode
              FundValue        =
                  if Map.containsKey "fund_value" r then dec "fund_value" else 0m
              SurrenderPenalty = f "surrender_penalty"
              SurrenderPenaltyYears = i "surrender_penalty_years"
              LapseRate        = f "lapse_rate"
              MaintenanceExpense = dec "maintenance_expense" })
