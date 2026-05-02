namespace Reservum.Risk

open Reservum.Core
open Reservum.Actuarial

/// Risk Margin under the Solvency II cost-of-capital approach.
///
///     RM = CoC * Σ_t  SCR_t * v(t+1)
///
/// where SCR_t is the projected non-hedgeable SCR at time t and v(t) is the
/// risk-free discount factor (without volatility adjustment).
module RiskMargin =

    /// EIOPA cost-of-capital rate (as published in the Delegated Acts).
    let CostOfCapital = 0.06

    /// Project the SCR forward as a fraction of remaining BEL. The default
    /// runoff pattern assumes SCR scales linearly with BEL, which is the
    /// standard simplification (Method 3) of the EIOPA Risk Margin
    /// guidelines.
    let projectScrRunoff (currentScr: decimal) (belPath: decimal[]) : decimal[] =
        let bel0 = belPath.[0]
        if bel0 = 0m then Array.zeroCreate belPath.Length
        else
            belPath |> Array.map (fun b -> currentScr * b / bel0)

    /// Compute the Risk Margin given a sequence of (year, projected SCR)
    /// points and a discount curve.
    let value (curve: Discount.Curve) (scrPath: decimal[]) : decimal =
        let mutable acc = 0m
        for t in 0 .. scrPath.Length - 1 do
            let df = Discount.factor curve (float (t + 1))
            acc <- acc + scrPath.[t] * decimal df
        acc * decimal CostOfCapital
