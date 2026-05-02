namespace Reservum.Actuarial

open System
open System.Collections.Generic
open Reservum.Core

/// Monthly projection cash flow record. All amounts are *expected* values,
/// already weighted by the survival probability up to the start of the
/// month, so the BEL is a simple weighted sum over the projection grid.
type Cashflow =
    { Month         : int       // 1-based month index from valuation date
      Date          : Date
      Premium       : decimal   // expected premium income (positive)
      DeathBenefit  : decimal   // expected death claim outflow
      MaturityBenefit : decimal // expected maturity payment outflow
      SurrenderBenefit: decimal
      Expenses      : decimal
      FundValueEnd  : decimal   // for unit-linked
      Survivors     : float     // fraction of original policy in force
    }

module CashFlow =

    /// Per-policy cache of projected qx by integer age, shared across
    /// projection runs for performance.
    let private qxCache = Dictionary<string * int, float>()

    let private cachedQx (table: MortalityTable) (age: int) : float =
        let key = table.Name, age
        match qxCache.TryGetValue key with
        | true, v -> v
        | _ ->
            let v = Mortality.qx table age
            qxCache.[key] <- v
            v

    /// Inflate an annual amount to the projection date using a flat CPI.
    let private inflate (annual: decimal) (cpi: float) (yearsFromIssue: float) : decimal =
        let factor = (1.0 + cpi) ** yearsFromIssue
        annual * decimal factor

    /// Premium amount at each premium-due date.
    let private premiumAtMonth (p: Policy) (month: int) : decimal =
        let perYear = PaymentMode.perYear p.PaymentMode
        if perYear = 0 then
            // Single-premium: paid at issue, never recurs.
            if month = 0 then p.AnnualPremium else 0m
        else
            // Premiums fall on month indices that are multiples of (12/perYear),
            // counted from the valuation date.
            let interval = 12 / perYear
            if month % interval = 0 then
                p.AnnualPremium / decimal perYear
            else 0m

    /// Surrender penalty rate at policy month `m`. The penalty grades to
    /// zero at the end of the surrender-penalty period.
    let private penaltyAt (p: Policy) (policyMonth: int) : float =
        let years = float policyMonth / 12.0
        let h     = float p.SurrenderPenaltyYears
        if years >= h then 0.0
        else p.SurrenderPenalty * (h - years) / h

    /// Project a single policy on a monthly grid out to `horizonMonths`.
    /// `cpi` is the CPI assumption used for expense inflation; `mortality`
    /// is the projected qx table (already aged-up via Improvement.project).
    let project
            (mortality: MortalityTable)
            (cpi: float)
            (horizonMonths: int)
            (p: Policy)
            : Cashflow[] =

        let result = ResizeArray<Cashflow>(horizonMonths)
        let mutable survivors = 1.0
        let mutable fund      = p.FundValue
        let valAge            = Policy.valuationAge p

        // Months remaining until contractual maturity (from valuation date).
        let endDate    = Date.addYears p.TermYears p.IssueDate
        let monthsToEnd = DayCount.monthsBetween p.ValuationDate endDate
        let h           = min horizonMonths monthsToEnd

        // UL fund growth assumption (deterministic central rate).
        let fundReturn = 0.04
        let monthlyReturn = fundReturn / 12.0

        for m in 1 .. h do
            let projDate    = Date.addMonths m p.ValuationDate
            let attainedAge = valAge + (m / 12)
            let qAnn        = cachedQx mortality attainedAge
            let qMonth      = Mortality.monthlyQxUdd qAnn

            // Fund grows at the start of the month, then charges/claims occur.
            fund <- fund * decimal (1.0 + monthlyReturn)

            // Lapse rate applied monthly.
            let monthlyLapse = p.LapseRate / 12.0

            // Premiums are due at the beginning of the period.
            let prem = premiumAtMonth p (m - 1)

            // Death benefit: payable at end of month for those who die.
            let deathProb   = qMonth * (1.0 - monthlyLapse)
            let surrProb    = monthlyLapse
            let dbAmount    =
                match p.Product with
                | UnitLinked -> max p.SumAssured fund
                | _          -> p.SumAssured

            let deathCf     = decimal deathProb * dbAmount * decimal survivors

            // Surrender pays the fund value (or proportionate sum assured)
            // net of the surrender penalty.
            let penalty     = penaltyAt p m
            let surrPayBase =
                match p.Product with
                | UnitLinked -> fund
                | _          -> p.SumAssured * decimal (float m / float (12 * p.TermYears))
            let surrPay     = surrPayBase * decimal (1.0 - penalty)
            let surrCf      = decimal surrProb * surrPay * decimal survivors

            // Expenses: maintenance per policy, inflated to projection date.
            let yearsSinceIssue =
                DayCount.yearFraction Act365F p.IssueDate projDate
            let expense = inflate p.MaintenanceExpense cpi yearsSinceIssue
            let expCf   = expense * decimal survivors / 12m

            // Maturity benefit: only at the final month of the contract.
            let matCf =
                if m = monthsToEnd then
                    match p.Product with
                    | Endowment  -> p.SumAssured * decimal survivors
                    | UnitLinked -> fund * decimal survivors
                    | _          -> 0m
                else 0m

            // Roll survivors forward.
            let stayProb = 1.0 - deathProb - surrProb
            survivors <- survivors * stayProb

            result.Add
                { Month            = m
                  Date             = projDate
                  Premium          = prem * decimal survivors
                  DeathBenefit     = deathCf
                  MaturityBenefit  = matCf
                  SurrenderBenefit = surrCf
                  Expenses         = expCf
                  FundValueEnd     = fund
                  Survivors        = survivors }

        result.ToArray()
