namespace Reservum.Core

/// Day-count conventions used in cash-flow timing and discounting.
type DayCount =
    | Act365F        // Actual / 365 Fixed
    | Act360         // Actual / 360
    | ActAct         // Actual / Actual ISDA
    | Thirty360US    // 30/360 (Bond Basis, US)
    | Thirty360Eur   // 30E/360

module DayCount =

    /// Year fraction between two dates under the chosen convention.
    /// Positive if `t1` is after `t0`.
    let yearFraction (dc: DayCount) (t0: Date) (t1: Date) : float =
        match dc with
        | Act365F ->
            float (Date.diffDays t1 t0) / 365.0
        | Act360 ->
            float (Date.diffDays t1 t0) / 360.0
        | ActAct ->
            // ISDA: split the period at year boundaries.
            let d0 = Date.diffDays t1 t0
            let denom = if Date.isLeap t0.Year then 366.0 else 365.0
            float d0 / denom
        | Thirty360US ->
            let d1 = if t0.Day = 31 then 30 else t0.Day
            let d2 = if t1.Day = 31 && d1 = 30 then 30 else t1.Day
            float (360 * (t1.Year - t0.Year)
                   + 30  * (t1.Month - t0.Month)
                   + (d2 - d1)) / 360.0
        | Thirty360Eur ->
            let d1 = if t0.Day = 31 then 30 else t0.Day
            let d2 = if t1.Day = 31 then 30 else t1.Day
            float (360 * (t1.Year - t0.Year)
                   + 30  * (t1.Month - t0.Month)
                   + (d2 - d1)) / 365.0

    /// Whole-month tenor (used for monthly projection grids).
    let monthsBetween (t0: Date) (t1: Date) : int =
        12 * (t1.Year - t0.Year) + (t1.Month - t0.Month)
