namespace Reservum.Risk

open Reservum.Core

/// Standard-formula SCR sub-modules under EIOPA. Only the life underwriting
/// sub-modules and a simplified market sub-module are implemented; health,
/// non-life and operational risk are out of scope of this library.
type ScrSubModule =
    | Mortality
    | Longevity
    | Lapse
    | Expense
    | Catastrophe
    | InterestUp
    | InterestDown
    | Equity

module Scr =

    /// EIOPA standard correlation between the life sub-modules. The matrix
    /// is symmetric; only one triangle needs to be supplied. Source:
    /// Commission Delegated Regulation (EU) 2015/35, Annex IV.
    let lifeCorr =
        [|
            // Mort  Long  Laps  Exp   Cat
            [| 1.00; 0.00; 0.00; 0.25; 0.25 |]   // Mortality
            [| 0.00; 1.00; 0.25; 0.25; 0.25 |]   // Longevity
            [| 0.00; 0.25; 1.00; 0.50; 0.25 |]   // Lapse
            [| 0.25; 0.25; 0.50; 1.00; 0.25 |]   // Expense
            [| 0.25; 0.25; 0.25; 0.25; 1.00 |]   // Catastrophe
        |]

    let private orderLife = [| Mortality; Longevity; Lapse; Expense; Catastrophe |]

    /// Aggregate sub-module SCRs using the square-root formula
    /// SCR = sqrt( Σ_ij  ρ_ij · |SCR_i| · |SCR_j| ).
    let aggregateLife (scrs: Map<ScrSubModule, decimal>) : decimal =
        let v =
            orderLife
            |> Array.map (fun m ->
                match Map.tryFind m scrs with
                | Some x -> abs (float x)
                | None   -> 0.0)
        let mutable acc = 0.0
        for i in 0 .. v.Length - 1 do
            for j in 0 .. v.Length - 1 do
                acc <- acc + lifeCorr.[i].[j] * v.[i] * v.[j]
        decimal (sqrt acc)

    /// Mortality sub-module: BEL re-valued under a permanent +15% increase
    /// in qx, less the base BEL. Only positive deltas contribute.
    let mortalityShock (baseBel: decimal) (shockedBel: decimal) : decimal =
        max 0m (shockedBel - baseBel)

    /// Longevity sub-module: -20% on qx (the shock direction is opposite to
    /// mortality, so an increase in liabilities is the loss case here).
    let longevityShock (baseBel: decimal) (shockedBel: decimal) : decimal =
        max 0m (shockedBel - baseBel)

    /// Lapse sub-module: max of (lapse-up shock, lapse-down shock, mass-lapse).
    let lapseShock (lapseUp: decimal) (lapseDown: decimal) (mass: decimal) : decimal =
        [| lapseUp; lapseDown; mass |]
        |> Array.map (fun x -> max 0m x)
        |> Array.max

    /// Combine market and life into the total Basic SCR.
    let aggregateBasic (life: decimal) (market: decimal) : decimal =
        // BSCR correlation between life and market is 0.25.
        let m, l = float market, float life
        decimal (sqrt (m * m + l * l + 2.0 * 0.25 * m * l))
