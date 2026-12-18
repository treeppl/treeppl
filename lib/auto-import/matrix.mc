-- Helpers for `matrix.tppl`, for things that TreePPL cannot express
-- directly.

include "mi-stats::linalg.mc"

-- Imported names are not visible to the files that import
-- `matrix.tppl`, thus it defines its own `Matrix` (and `RevRateMatrix`)
-- as aliases of these.
type TpplMatrix a = Matrix a
type TpplRevRateMatrix = RevRateMatrix

-- TreePPL has no tuples.
let _mtxPairFst : all a. all b. (a, b) -> a = lam p. p.0
let _mtxPairSnd : all a. all b. (a, b) -> b = lam p. p.1
