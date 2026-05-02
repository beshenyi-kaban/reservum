namespace Reservum.Actuarial

open Reservum.Core

/// Present-value formulas for level life annuities and term assurances,
/// expressed via commutation functions.
module Annuity =

    /// Whole-life annuity-due: ä_x = N_x / D_x. Pays 1 at the start of each
    /// year while (x) is alive.
    let aDue (c: Commutation) (age: int) : float =
        Commutation.nx c age / Commutation.dx c age

    /// Whole-life annuity-immediate: a_x = (N_x - D_x) / D_x. Pays 1 at the
    /// end of each year while (x) is alive.
    let aImmediate (c: Commutation) (age: int) : float =
        (Commutation.nx c age - Commutation.dx c age) / Commutation.dx c age

    /// n-year temporary annuity-due: ä_{x:n|} = (N_x - N_{x+n}) / D_x.
    let aDueTemp (c: Commutation) (age: int) (n: int) : float =
        let nxn =
            if age + n > c.Table.MaxAge then 0.0
            else Commutation.nx c (age + n)
        (Commutation.nx c age - nxn) / Commutation.dx c age

    /// Whole-life assurance: A_x = M_x / D_x. Pays 1 at the end of the year
    /// of death.
    let assurance (c: Commutation) (age: int) : float =
        Commutation.mx c age / Commutation.dx c age

    /// n-year term assurance: A^1_{x:n|} = (M_x - M_{x+n}) / D_x.
    let termAssurance (c: Commutation) (age: int) (n: int) : float =
        let mxn =
            if age + n > c.Table.MaxAge then 0.0
            else Commutation.mx c (age + n)
        (Commutation.mx c age - mxn) / Commutation.dx c age

    /// n-year endowment: pays 1 on death within n years OR on survival to
    /// age x+n.   A_{x:n|} = A^1_{x:n|} + n_E_x  with n_E_x = D_{x+n}/D_x.
    let endowment (c: Commutation) (age: int) (n: int) : float =
        let pure_ =
            if age + n > c.Table.MaxAge then 0.0
            else Commutation.dx c (age + n) / Commutation.dx c age
        termAssurance c age n + pure_
