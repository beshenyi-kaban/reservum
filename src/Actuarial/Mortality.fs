namespace Reservum.Actuarial

open Reservum.Core

/// Mortality table: one-year probability of death qx for integer ages.
/// Tables are stored as the exhaustive vector qx[x] for x in [minAge, maxAge].
/// qx[x] is the probability that a life aged exactly x dies before reaching
/// age x+1 (the "year of age" convention used by the IAM and CMI tables).
type MortalityTable =
    { Name        : string
      MinAge      : int
      MaxAge      : int
      Qx          : float[]
      /// Optional select-period table indexed by [duration, age].
      /// `None` means an ultimate-only table.
      Select      : float[,] option
      SelectYears : int }

module Mortality =

    /// Build an ultimate-only table from a qx vector starting at `minAge`.
    let ofUltimate (name: string) (minAge: int) (qx: float[]) : MortalityTable =
        { Name        = name
          MinAge      = minAge
          MaxAge      = minAge + qx.Length - 1
          Qx          = qx
          Select      = None
          SelectYears = 0 }

    /// Look up qx for an integer age, clamped to the table range.
    let qx (t: MortalityTable) (age: int) : float =
        let a = max t.MinAge (min t.MaxAge age)
        t.Qx.[a - t.MinAge]

    /// Look up qx for a (duration, age) pair on a select/ultimate table.
    /// `duration` is the number of complete policy years since issue;
    /// after `SelectYears` durations the ultimate column is used.
    let qxSelect (t: MortalityTable) (duration: int) (age: int) : float =
        match t.Select with
        | None -> qx t age
        | Some sel ->
            if duration >= t.SelectYears then qx t age
            else
                let a = max t.MinAge (min t.MaxAge age)
                sel.[duration, a - t.MinAge]

    /// Probability of survival from age `x` to age `x + n` (n integer).
    let npx (t: MortalityTable) (x: int) (n: int) : float =
        let mutable p = 1.0
        for k in 0 .. n - 1 do
            p <- p * (1.0 - qx t (x + k))
        p

    /// Fractional-age survival probability under the constant force of
    /// mortality (CFM) assumption: tpx = (1 - qx)^t for 0 <= t <= 1.
    let fractionalPx (qx1: float) (t: float) : float =
        // CFM equivalent form, numerically stable for small qx.
        System.Math.Pow(1.0 - qx1, t)

    /// Convert an annual qx into an equivalent monthly qx under UDD
    /// (uniform distribution of deaths within the year of age).
    let monthlyQxUdd (qxAnnual: float) : float =
        // Under UDD, deaths are spread uniformly across the year, so the
        // monthly probability is simply qx / 12.
        qxAnnual / 12.0
