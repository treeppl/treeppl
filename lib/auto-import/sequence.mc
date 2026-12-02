include "bool.mc"
include "common.mc"
include "seq.mc"

let seqSnoc = snoc
let seqCons = cons
let seqCreate = create
let seqConcat = concat
let seqLength = length
let seqMap = map
let seqMapi = mapi
let seqZipWith = zipWith
let seqSubsequence = subsequence
let seqFoldl = foldl
let seqFoldli = foldli
let seqAny = any
let seqAll = lam p. lam s. not (any (compose not p) s)

let seqKroneckerDelta : Int -> Int -> [Float] = lam i. lam n.
  let k = subi i 1 in
  let delta = lam x. if eqi k x then 1.0 else 0.0 in
  map delta (range 0 n 1)

mexpr 
utest seqKroneckerDelta 1 1 with [1.] in 
utest seqKroneckerDelta 1 3 with [1., 0., 0.] in 
utest seqKroneckerDelta 2 3 with [0., 1., 0.] in 
utest seqKroneckerDelta 3 5 with [0., 0., 1., 0., 0.] in 
()
