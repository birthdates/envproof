module EnvProof.Interpolate
  ( analyzeInterpolation
  , extractRefs
  ) where

import Data.Char (isAlphaNum)
import Data.List (nub)
import EnvProof.Types

-- | Extract variable references of the form ${VAR} or ${VAR:-default}.
extractRefs :: String -> [(String, Maybe String)]
extractRefs [] = []
extractRefs ('$' : '{' : rest) =
  let (inner, after) = break (== '}') rest
  in case after of
       ('}' : more) ->
         let (name, def) = splitDefault inner
         in if null name
              then extractRefs more
              else (name, def) : extractRefs more
       _ -> []
extractRefs ('$' : rest) =
  let (name, after) = span (\c -> isAlphaNum c || c == '_') rest
  in if null name
       then extractRefs after
       else (name, Nothing) : extractRefs after
extractRefs (_ : rest) = extractRefs rest

splitDefault :: String -> (String, Maybe String)
splitDefault s = go [] s
  where
    go acc [] = (reverse acc, Nothing)
    go acc (':' : '-' : rest) = (reverse acc, Just rest)
    go acc (c : cs) = go (c : acc) cs

-- | Build dependency graph, detect cycles via DFS, and expand values.
analyzeInterpolation :: EnvFile -> InterpolationResult
analyzeInterpolation env =
  let kv = [(entryKey e, entryValue e) | e <- envEntries env]
      edges = nub
        [ GraphEdge k refName
        | (k, v) <- kv
        , (refName, _) <- extractRefs v
        ]
      cycles = findCycles (map fst kv) edges
      unresolved = nub
        [ (k, refName)
        | (k, v) <- kv
        , (refName, Nothing) <- extractRefs v
        , lookup refName kv == Nothing
        ]
      expanded = [(k, expandValue kv [] v) | (k, v) <- kv]
  in InterpolationResult
       { interpExpanded   = expanded
       , interpEdges      = edges
       , interpCycles     = cycles
       , interpUnresolved = unresolved
       }

expandValue :: [(String, String)] -> [String] -> String -> String
expandValue _ _ [] = []
expandValue kv stack ('$' : '{' : rest) =
  let (inner, after) = break (== '}') rest
  in case after of
       ('}' : more) ->
         let (name, def) = splitDefault inner
             replacement
               | name `elem` stack = "${" ++ name ++ "}"
               | otherwise =
                   case lookup name kv of
                     Just v  -> expandValue kv (name : stack) v
                     Nothing -> maybe ("${" ++ name ++ "}") id def
         in replacement ++ expandValue kv stack more
       _ -> '$' : '{' : rest
expandValue kv stack (c : cs) = c : expandValue kv stack cs

-- | Find simple directed cycles using DFS with a recursion stack.
findCycles :: [String] -> [GraphEdge] -> [[String]]
findCycles nodes edges = nub (concatMap (dfs []) nodes)
  where
    neighbors n = [edgeTo e | e <- edges, edgeFrom e == n]

    dfs path curr
      | curr `elem` path =
          let cycleTail = dropWhile (/= curr) (reverse path)
          in [cycleTail ++ [curr]]
      | otherwise =
          concatMap (dfs (curr : path)) (neighbors curr)
