-- Support for matrices (`Matrix` from `mi-stats::linalg.mc`) in the
-- TreePPL compiler, registered by `registerMatrixFunctions` in
-- `src/treeppl-to-coreppl/compile.mc`.

include "basic-types.mc"
include "bool.mc"
include "json.mc"
include "map.mc"
include "option.mc"
include "seq.mc"
include "string.mc"
include "mi-stats::linalg.mc"

-- JSON serialization. The format is that of the earlier, record-based,
-- matrix implementation:
--
--   {"m": rows, "n": columns, "arr": [elements, in row-major order]}
let matrixSerializeJson : all a. (a -> JsonValue) -> Matrix a -> JsonValue =
  lam serElem. lam m.
    JsonObject (mapFromSeq cmpString
      [ ("m", JsonInt (matrixNumRows m))
      , ("n", JsonInt (matrixNumCols m))
      , ("arr", JsonArray (map serElem (matrixToSeq m)))
      ])

-- Only matrices of reals can be created at the moment, thus this only
-- deserializes those.
let matrixDeserializeJson : (JsonValue -> Option Float) -> JsonValue -> Option (Matrix Float) =
  lam deserElem. lam json.
    match json with JsonObject o then
      match (mapLookup "m" o, mapLookup "n" o, mapLookup "arr" o)
      with (Some (JsonInt m), Some (JsonInt n), Some (JsonArray arr)) then
        if and (and (geqi m 0) (geqi n 0)) (eqi (length arr) (muli m n)) then
          optionMap (matrixCreatef m n) (optionMapM deserElem arr)
        else None ()
      else None ()
    else None ()

-- Temporary workaround for exposing a matrix equality function
-- specialized to floats to treeppl. Can be removed when the old
-- implementation of the graph is removed. The generated equality
-- functions pass the element equality function as the first argument;
-- only matrices of reals exist in TreePPL, so this ignores it and
-- uses `matrixEqf` (rather than the generic `matrixEq`, which calls
-- the element equality for each element). The parameter must have a
-- function type, or `-m mcmc-graph` cannot remove the (higher-order)
-- argument when the function is used more than once.
let matrixEqTppl : (Float -> Float -> Bool) -> Matrix Float -> Matrix Float -> Bool =
  lam. lam a. lam b. matrixEqf a b

mexpr

let m = matrixCreatef 2 3 [1., 2., 3., 4., 5., 6.] in
let json = matrixSerializeJson (lam x. JsonFloat x) m in
utest json2string json with "{\"m\":2,\"n\":3,\"arr\":[1.0,2.0,3.0,4.0,5.0,6.0]}" in
let deser = lam x. match x with JsonFloat f then Some f else None () in
utest matrixDeserializeJson deser json with Some m using optionEq matrixEqf in
let mk = lam m. lam n. lam arr.
  JsonObject (mapFromSeq cmpString
    [("m", JsonInt m), ("n", JsonInt n), ("arr", JsonArray (map (lam x. JsonFloat x) arr))]) in
utest matrixDeserializeJson deser (mk 2 2 [1., 2., 3.]) with None () using optionEq matrixEqf in
utest matrixDeserializeJson deser (mk (negi 1) (negi 1) [1.]) with None () using optionEq matrixEqf in
utest matrixDeserializeJson deser (JsonArray []) with None () using optionEq matrixEqf in
()
