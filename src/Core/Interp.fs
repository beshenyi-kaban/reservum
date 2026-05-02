namespace Reservum.Core

/// Interpolation helpers used for mortality table extrapolation, curve
/// bootstrapping, and improvement scales.
module Interp =

    /// Locate the segment such that xs.[i] <= x < xs.[i+1].
    /// Returns the lower index, clamped to [0, n-2].
    let private bracket (xs: float[]) (x: float) : int =
        let n = xs.Length
        if n < 2 then 0
        else
            let mutable lo = 0
            let mutable hi = n - 1
            while hi - lo > 1 do
                let mid = (lo + hi) / 2
                if xs.[mid] < x then lo <- mid
                else hi <- mid
            lo

    /// Piecewise-linear interpolation. Out-of-range queries are flat-extrapolated
    /// from the nearest endpoint.
    let linear (xs: float[]) (ys: float[]) (x: float) : float =
        let n = xs.Length
        if n = 0 then nan
        elif x <= xs.[0] then ys.[0]
        elif x >= xs.[n - 1] then ys.[n - 1]
        else
            let i = bracket xs x
            let t = (x - xs.[i]) / (xs.[i + 1] - xs.[i])
            ys.[i] + t * (ys.[i + 1] - ys.[i])

    /// Log-linear interpolation, applied to non-negative values such as
    /// discount factors and survival probabilities.
    let logLinear (xs: float[]) (ys: float[]) (x: float) : float =
        let n = xs.Length
        if n = 0 then nan
        elif x <= xs.[0] then ys.[0]
        elif x >= xs.[n - 1] then ys.[n - 1]
        else
            let i = bracket xs x
            let t = (x - xs.[i]) / (xs.[i + 1] - xs.[i])
            ys.[i] + t * (ys.[i + 1] - ys.[i])

    /// Monotone cubic (Fritsch-Carlson) — used for smooth improvement
    /// scales where linear interpolation produces visible kinks.
    let monotoneCubic (xs: float[]) (ys: float[]) (x: float) : float =
        // Lightweight implementation; falls back to linear at the boundaries.
        let n = xs.Length
        if n < 3 then linear xs ys x
        elif x <= xs.[0] then ys.[0]
        elif x >= xs.[n - 1] then ys.[n - 1]
        else
            let i = bracket xs x
            let h = xs.[i + 1] - xs.[i]
            let m0 =
                if i = 0 then (ys.[1] - ys.[0]) / h
                else (ys.[i + 1] - ys.[i - 1]) / (xs.[i + 1] - xs.[i - 1])
            let m1 =
                if i = n - 2 then (ys.[n - 1] - ys.[n - 2]) / h
                else (ys.[i + 2] - ys.[i]) / (xs.[i + 2] - xs.[i])
            let t = (x - xs.[i]) / h
            let h00 = (1.0 + 2.0 * t) * (1.0 - t) * (1.0 - t)
            let h10 = t * (1.0 - t) * (1.0 - t)
            let h01 = t * t * (3.0 - 2.0 * t)
            let h11 = t * t * (t - 1.0)
            h00 * ys.[i] + h10 * h * m0 + h01 * ys.[i + 1] + h11 * h * m1
