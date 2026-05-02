namespace Reservum.Actuarial

open Reservum.Core

/// Classical commutation functions Dx, Nx, Cx, Mx for a (table, flat-rate)
/// pair. These are convenient when valuing many policies on the same
/// mortality assumption and a flat technical interest rate.
type Commutation =
    { Table  : MortalityTable
      Rate   : float          // annual technical rate, e.g. 0.0125
      L0     : float          // radix
      Dx     : float[]        // Dx[x - MinAge]
      Nx     : float[]        // Nx[x - MinAge]
      Cx     : float[]        // Cx[x - MinAge]
      Mx     : float[] }      // Mx[x - MinAge]

module Commutation =

    let build (table: MortalityTable) (rate: float) (l0: float) : Commutation =
        let v = 1.0 / (1.0 + rate)
        let n = table.MaxAge - table.MinAge + 1

        // lx vector (number of survivors)
        let lx = Array.zeroCreate (n + 1)
        lx.[0] <- l0
        for i in 0 .. n - 1 do
            lx.[i + 1] <- lx.[i] * (1.0 - table.Qx.[i])

        // Dx = v^x * lx
        let dx =
            Array.init n (fun i ->
                let x = i  // measured from MinAge
                System.Math.Pow(v, float x) * lx.[i + 1])

        // Cx = v^(x+1) * (lx - lx+1)   [discounted deaths]
        let cx =
            Array.init n (fun i ->
                System.Math.Pow(v, float (i + 1)) * (lx.[i] - lx.[i + 1]))

        // Nx = sum_{k>=x} Dk
        let nx = Array.zeroCreate n
        nx.[n - 1] <- dx.[n - 1]
        for i in n - 2 .. -1 .. 0 do
            nx.[i] <- nx.[i + 1] + dx.[i]

        // Mx = sum_{k>=x} Ck
        let mx = Array.zeroCreate n
        mx.[n - 1] <- cx.[n - 1]
        for i in n - 2 .. -1 .. 0 do
            mx.[i] <- mx.[i + 1] + cx.[i]

        { Table = table; Rate = rate; L0 = l0
          Dx = dx; Nx = nx; Cx = cx; Mx = mx }

    let private idx (c: Commutation) (age: int) =
        age - c.Table.MinAge

    let dx (c: Commutation) (age: int) = c.Dx.[idx c age]
    let nx (c: Commutation) (age: int) = c.Nx.[idx c age]
    let cx (c: Commutation) (age: int) = c.Cx.[idx c age]
    let mx (c: Commutation) (age: int) = c.Mx.[idx c age]
