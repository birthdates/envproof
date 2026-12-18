module EnvProof.Drift
  ( computeDrift
  , computeMultiDrift
  ) where

import Data.List (nub)
import EnvProof.Types

-- | Compare a target EnvFile against a baseline EnvFile.
computeDrift :: EnvFile -> EnvFile -> [DriftItem]
computeDrift base target =
  let baseKV   = [(entryKey e, entryValue e) | e <- envEntries base]
      targetKV = [(entryKey e, entryValue e) | e <- envEntries target]
      allKeys  = nub (map fst baseKV ++ map fst targetKV)
  in concatMap (compareKey baseKV targetKV) allKeys
  where
    compareKey bKV tKV k =
      case (lookup k bKV, lookup k tKV) of
        (Just bv, Nothing) ->
          [DriftItem k DriftMissing (envName base) (envName target) (Just bv) Nothing]
        (Nothing, Just tv) ->
          [DriftItem k DriftExtra (envName base) (envName target) Nothing (Just tv)]
        (Just bv, Just tv)
          | bv /= tv ->
              [DriftItem k DriftChanged (envName base) (envName target) (Just bv) (Just tv)]
        _ -> []

-- | Compute drift of every subsequent EnvFile relative to the first (baseline).
computeMultiDrift :: [EnvFile] -> [DriftItem]
computeMultiDrift []          = []
computeMultiDrift [_]         = []
computeMultiDrift (base:rest) = concatMap (computeDrift base) rest
