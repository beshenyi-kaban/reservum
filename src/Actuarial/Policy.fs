namespace Reservum.Actuarial

open Reservum.Core

/// Product family. Determines which projection rules apply.
type Product =
    | Term
    | WholeLife
    | Endowment
    | UnitLinked
    | Annuity

type PaymentMode =
    | Annual
    | SemiAnnual
    | Quarterly
    | Monthly
    | SinglePremium

module PaymentMode =
    let perYear = function
        | Annual        -> 1
        | SemiAnnual    -> 2
        | Quarterly     -> 4
        | Monthly       -> 12
        | SinglePremium -> 0

type Sex = Male | Female | Unisex

/// One model point (a single policy or a homogeneous group of policies).
type Policy =
    { PolicyId        : string
      Product         : Product
      IssueDate       : Date
      ValuationDate   : Date
      Sex             : Sex
      DateOfBirth     : Date
      TermYears       : int
      SumAssured      : decimal
      AnnualPremium   : decimal
      PaymentMode     : PaymentMode
      /// Unit-linked fund value at the valuation date. Zero for non-UL.
      FundValue       : decimal
      /// Annual surrender penalty rate as a fraction of the fund/sum assured.
      /// Decreases linearly to zero at the surrender-penalty horizon.
      SurrenderPenalty : float
      SurrenderPenaltyYears : int
      /// Lapse-rate assumption (annual).
      LapseRate       : float
      /// Annual maintenance expense per policy at issue (inflated by CPI).
      MaintenanceExpense : decimal }

module Policy =

    /// Age last birthday at the valuation date.
    let valuationAge (p: Policy) : int =
        Date.ageAt p.DateOfBirth p.ValuationDate

    /// Years remaining until policy maturity from the valuation date.
    let remainingTerm (p: Policy) : int =
        let endDate = Date.addYears p.TermYears p.IssueDate
        max 0 ((Date.diffDays endDate p.ValuationDate) / 365)

    /// Whether the policy is still in force at the valuation date.
    let inForce (p: Policy) : bool =
        Date.compare p.ValuationDate (Date.addYears p.TermYears p.IssueDate) <= 0
