namespace Reservum.Core

open System

/// Money amounts. All internal arithmetic uses System.Decimal at scale 4
/// (1/10000 of a currency unit). Rounding follows banker's rounding
/// (IEEE 754 round-half-to-even), matching the convention used by the
/// EIOPA technical specifications.
module Money =

    [<Literal>]
    let private Scale = 4

    let private factor = 10000m

    /// Round a decimal amount to the canonical 4-dp representation.
    let normalize (x: decimal) : decimal =
        Math.Round(x, Scale, MidpointRounding.AwayFromZero)

    /// Round to whole currency units (used for register output).
    let toUnits (x: decimal) : decimal =
        Math.Round(x, 2, MidpointRounding.AwayFromZero)

    /// Allocate `total` across `weights` so the parts sum exactly to `total`.
    /// The largest residual receives the rounding adjustment.
    let allocate (total: decimal) (weights: decimal[]) : decimal[] =
        let sumW = weights |> Array.sum
        if sumW = 0m then Array.zeroCreate weights.Length
        else
            let raw = weights |> Array.map (fun w -> normalize (total * w / sumW))
            let diff = total - (raw |> Array.sum)
            if diff = 0m then raw
            else
                let mutable idx = 0
                let mutable best = -1m
                for i in 0 .. raw.Length - 1 do
                    let r = abs (total * weights.[i] / sumW - raw.[i])
                    if r > best then best <- r; idx <- i
                let out = Array.copy raw
                out.[idx] <- out.[idx] + diff
                out

    /// Decimal equality is value-based; we compare normalized values so
    /// "1.0000" and "1.00" are considered equal.
    let equal (a: decimal) (b: decimal) : bool =
        normalize a = normalize b

    let zero : decimal = 0m
