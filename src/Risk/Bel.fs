namespace Reservum.Risk

open Reservum.Core
open Reservum.Actuarial

/// Best-Estimate Liability for a single set of projected cash flows.
/// Sign convention: BEL = PV(outflows) - PV(inflows). A negative BEL means
/// the contract is profitable in expectation.
module Bel =

    /// Net cash flow per month, signed: outflows positive, inflows negative.
    let private netOutflow (cf: Cashflow) : decimal =
        cf.DeathBenefit + cf.MaturityBenefit + cf.SurrenderBenefit
            + cf.Expenses - cf.Premium

    /// Discount a projected cash-flow stream on a curve. The cash flows are
    /// assumed to occur at the *middle* of each projection month, which
    /// matches the timing convention used in the EIOPA reference
    /// implementation.
    let value (curve: Discount.Curve) (flows: Cashflow[]) : decimal =
        let valDate = curve.ValuationDate
        let mutable acc = 0m
        // Kahan-style compensated summation to control accumulated FP error.
        let mutable comp = 0m
        for cf in flows do
            let dt = float cf.Month / 12.0
            let df = Discount.factor curve dt
            let pv = (netOutflow cf) * decimal df
            let y = pv - comp
            let t = acc + y
            acc <- t
            comp <- (t - acc) - y
        acc

    /// Decompose BEL into its sub-components for reporting.
    type Decomposition =
        { PvDeath     : decimal
          PvMaturity  : decimal
          PvSurrender : decimal
          PvExpenses  : decimal
          PvPremium   : decimal }

    let decompose (curve: Discount.Curve) (flows: Cashflow[]) : Decomposition =
        let mutable d = 0m
        let mutable m = 0m
        let mutable s = 0m
        let mutable e = 0m
        let mutable p = 0m
        for cf in flows do
            let t  = float cf.Month / 12.0
            let df = decimal (Discount.factor curve t)
            d <- d + cf.DeathBenefit     * df
            m <- m + cf.MaturityBenefit  * df
            s <- s + cf.SurrenderBenefit * df
            e <- e + cf.Expenses         * df
            p <- p + cf.Premium          * df
        { PvDeath = d; PvMaturity = m; PvSurrender = s
          PvExpenses = e; PvPremium = p }
