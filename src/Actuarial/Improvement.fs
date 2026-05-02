namespace Reservum.Actuarial

open Reservum.Core

/// Mortality improvement scales (CMI, MP-2014, etc.). Improvement rates are
/// supplied per (age, calendar-year) and applied multiplicatively to the
/// base qx:
///     qx(age, t) = qx_base(age) * Π_{k=base..t-1} (1 - i(age, k))
///
/// `BaseYear` is the calendar year for which the base table was calibrated.
type ImprovementScale =
    { BaseYear : int
      MinAge   : int
      MaxAge   : int
      MinYear  : int
      MaxYear  : int
      /// rates.[year - MinYear, age - MinAge] = annual improvement (0..1).
      Rates    : float[,] }

module Improvement =

    let rate (s: ImprovementScale) (age: int) (year: int) : float =
        let a = max s.MinAge (min s.MaxAge age)
        let y = max s.MinYear (min s.MaxYear year)
        s.Rates.[y - s.MinYear, a - s.MinAge]

    /// Cumulative improvement factor F such that qx(age, year) = qx_base * F.
    let factor (s: ImprovementScale) (age: int) (year: int) : float =
        // Linear-in-time approximation of (1 - i)^Δt, accurate to second
        // order for the small annual rates (typically < 3%) used in
        // longevity projections.
        let dt = year - s.BaseYear
        if dt = 0 then 1.0
        elif dt > 0 then
            let mutable acc = 1.0
            for y in s.BaseYear .. year - 1 do
                acc <- acc * (1.0 - rate s age year)
            acc
        else
            // Backwards projection (re-inflate to a prior year).
            let mutable acc = 1.0
            for y in year .. s.BaseYear - 1 do
                acc <- acc / (1.0 - rate s age y)
            acc

    /// Apply the scale to a base table, producing the projected qx vector
    /// for calendar year `year`.
    let project (s: ImprovementScale) (year: int) (table: MortalityTable) : MortalityTable =
        let qx' =
            table.Qx
            |> Array.mapi (fun i q ->
                let age = table.MinAge + i
                q * factor s age year)
        { table with Qx = qx'; Name = sprintf "%s@%d" table.Name year }
