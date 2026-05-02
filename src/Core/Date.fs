namespace Reservum.Core

open System

/// Calendar date used throughout the projection engine. Time-of-day is
/// always implicit start-of-day in the valuation time zone.
[<Struct>]
type Date =
    val Year  : int
    val Month : int
    val Day   : int
    new (y, m, d) = { Year = y; Month = m; Day = d }
    override this.ToString() =
        sprintf "%04d-%02d-%02d" this.Year this.Month this.Day

module Date =

    /// Standard Gregorian leap-year rule.
    let isLeap (y: int) : bool =
        (y % 4 = 0 && y % 100 <> 0) || (y % 400 = 0)

    let daysInMonth (y: int) (m: int) : int =
        match m with
        | 1 | 3 | 5 | 7 | 8 | 10 | 12 -> 31
        | 4 | 6 | 9 | 11              -> 30
        | 2 -> if isLeap y then 29 else 28
        | _ -> invalidArg "m" "month must be 1..12"

    let private toDateTime (d: Date) =
        DateTime(d.Year, d.Month, d.Day)

    let private fromDateTime (dt: DateTime) =
        Date(dt.Year, dt.Month, dt.Day)

    /// Days between `b` and `a` (a - b). Negative if a < b.
    let diffDays (a: Date) (b: Date) : int =
        let span = (toDateTime a) - (toDateTime b)
        int span.TotalDays

    /// Add an integer number of days.
    let addDays (n: int) (d: Date) : Date =
        (toDateTime d).AddDays(float n) |> fromDateTime

    /// Add `n` months. The day-of-month is clamped to the resulting
    /// month length (so addMonths 1 (Jan-31) = Feb-28/29).
    let addMonths (n: int) (d: Date) : Date =
        let total = d.Month + n
        let years = (total - 1) / 12
        let mm    = ((total - 1) % 12) + 1
        let yy    = d.Year + years
        let dd    = min d.Day (daysInMonth yy mm)
        Date(yy, mm, dd)

    let addYears (n: int) (d: Date) : Date =
        let dd = min d.Day (daysInMonth (d.Year + n) d.Month)
        Date(d.Year + n, d.Month, dd)

    /// Calendar age (last birthday) at date `asOf`.
    let ageAt (dob: Date) (asOf: Date) : int =
        let mutable a = asOf.Year - dob.Year
        if asOf.Month < dob.Month
           || (asOf.Month = dob.Month && asOf.Day < dob.Day) then
            a <- a - 1
        a

    let compare (a: Date) (b: Date) : int =
        if a.Year <> b.Year then compare a.Year b.Year
        elif a.Month <> b.Month then compare a.Month b.Month
        else compare a.Day b.Day

    let min a b = if compare a b <= 0 then a else b
    let max a b = if compare a b >= 0 then a else b

    let parseIso (s: string) : Date =
        // Tolerates "yyyy-MM-dd" and "yyyy/MM/dd".
        let parts = s.Split([|'-'; '/'|])
        Date(int parts.[0], int parts.[1], int parts.[2])
