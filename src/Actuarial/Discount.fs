namespace Reservum.Actuarial

open Reservum.Core

/// Risk-free discount curve. Stored as annually compounded zero rates at a
/// set of pillar tenors (in years from the valuation date). Off-pillar
/// queries use log-linear interpolation on the discount factor, which is
/// equivalent to linear interpolation on the zero rate when the pillars
/// are evenly spaced.
type Curve =
    { ValuationDate : Date
      Tenors        : float[]   // years
      ZeroRates     : float[]   // annual compounding, e.g. 0.0345
      VolAdj        : float     // EIOPA volatility adjustment (added to spot)
    }

module Discount =

    /// Spot zero rate at tenor `t` (years), including any volatility adjustment.
    let spot (c: Curve) (t: float) : float =
        Interp.linear c.Tenors c.ZeroRates t + c.VolAdj

    /// Discount factor at tenor `t`. Uses annual compounding:
    ///     P(0, t) = (1 + r)^(-t)
    let factor (c: Curve) (t: float) : float =
        if t <= 0.0 then 1.0
        else
            let r = spot c t
            System.Math.Exp(-r * t)

    /// Discount factor between two arbitrary dates.
    let factorBetween (c: Curve) (t0: Date) (t1: Date) : float =
        let y0 = DayCount.yearFraction Act365F c.ValuationDate t0
        let y1 = DayCount.yearFraction Act365F c.ValuationDate t1
        factor c y1 / factor c y0

    /// Forward zero rate from t0 to t1 (annual compounding).
    let forward (c: Curve) (t0: float) (t1: float) : float =
        if t1 <= t0 then 0.0
        else
            let p0 = factor c t0
            let p1 = factor c t1
            (p0 / p1) ** (1.0 / (t1 - t0)) - 1.0

    /// Bootstrap a curve from par swap rates. Pillars are taken from the input.
    let bootstrapFromPar (valDate: Date) (tenors: float[]) (parRates: float[]) : Curve =
        // For a par swap with annual coupons, the zero rate at the final pillar
        // satisfies: 1 = c * Σ P(0, ti) + P(0, T).
        let n = tenors.Length
        let z = Array.zeroCreate n
        for i in 0 .. n - 1 do
            let c = parRates.[i]
            let mutable acc = 0.0
            for j in 0 .. i - 1 do
                acc <- acc + c * System.Math.Exp(-z.[j] * tenors.[j])
            let pT = (1.0 - acc) / (1.0 + c)
            z.[i] <- -System.Math.Log(pT) / tenors.[i]
        { ValuationDate = valDate
          Tenors        = tenors
          ZeroRates     = z
          VolAdj        = 0.0 }
