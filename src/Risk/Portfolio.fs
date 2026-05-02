namespace Reservum.Risk

open System.Collections.Concurrent
open Reservum.Core
open Reservum.Actuarial

type Assumptions =
    { ValuationDate    : Date
      Curve            : Discount.Curve
      Mortality        : MortalityTable
      Improvement      : ImprovementScale option
      ExpenseInflation : float
      HorizonYears     : int }

module Assumptions =
    let Default =
        { ValuationDate    = Date(2026, 1, 1)
          Curve            = Unchecked.defaultof<Discount.Curve>
          Mortality        = Unchecked.defaultof<MortalityTable>
          Improvement      = None
          ExpenseInflation = 0.02
          HorizonYears     = 60 }

type PortfolioResult =
    { BestEstimate : decimal
      RiskMargin   : decimal
      Scr          : decimal
      PolicyCount  : int }

module Portfolio =

    /// Project and value a single policy.
    let private valueOne (a: Assumptions) (p: Policy) : decimal * Cashflow[] =
        let table =
            match a.Improvement with
            | Some s -> Improvement.project s a.ValuationDate.Year a.Mortality
            | None   -> a.Mortality
        let h = a.HorizonYears * 12
        let cf = CashFlow.project table a.ExpenseInflation h p
        Bel.value a.Curve cf, cf

    /// Value an entire portfolio in parallel.
    let value (a: Assumptions) (policies: Policy[]) : PortfolioResult =
        let bels = ConcurrentBag<decimal>()
        policies
        |> Array.Parallel.iter (fun p ->
            let bel, _ = valueOne a p
            bels.Add bel)

        let totalBel = bels |> Seq.sum

        // Mortality up-shock for SCR_mort (simplified portfolio re-valuation).
        let shocked =
            { a with
                Mortality =
                    let q' = a.Mortality.Qx |> Array.map (fun q -> q * 1.15)
                    { a.Mortality with Qx = q' } }
        let shockedBel =
            policies
            |> Array.sumBy (fun p ->
                let v, _ = valueOne shocked p
                v)
        let scrMort = Scr.mortalityShock totalBel shockedBel

        let scrLife =
            Scr.aggregateLife (Map.ofList [ Scr.Mortality, scrMort ])

        // Risk margin assumes a flat run-off.
        let belPath = Array.init a.HorizonYears (fun t ->
            totalBel * decimal (float (a.HorizonYears - t) / float a.HorizonYears))
        let scrPath = RiskMargin.projectScrRunoff scrLife belPath
        let rm      = RiskMargin.value a.Curve scrPath

        { BestEstimate = totalBel
          RiskMargin   = rm
          Scr          = scrLife
          PolicyCount  = policies.Length }
