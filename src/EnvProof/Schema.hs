module EnvProof.Schema
  ( parseSchemaContent
  , parseSchemaFile
  , validateEnvAgainstSchema
  , valueMatchesType
  ) where

import Data.Char (isDigit, toLower)
import Data.List (isPrefixOf, isSuffixOf)
import EnvProof.Lexer (trim)
import EnvProof.Types
import Text.Read (readMaybe)

-- | Parse a .env.schema file from disk.
parseSchemaFile :: FilePath -> IO (Either [Diagnostic] Schema)
parseSchemaFile path = do
  content <- readFile path
  pure (parseSchemaContent path content)

-- | Parse schema contract lines of the form:
--   KEY: type [required|optional] [secret] [default=VAL] [min=N] [max=N] # description
parseSchemaContent :: FilePath -> String -> Either [Diagnostic] Schema
parseSchemaContent path content =
  let ls = zip [1 ..] (lines content)
      (diags, rules) = foldr step ([], []) ls
  in if null diags
       then Right (Schema rules)
       else Left diags
  where
    step (lineNo, rawLine) (ds, rs) =
      let stripped = trim rawLine
      in if null stripped || head stripped == '#'
           then (ds, rs)
           else case parseRuleLine path lineNo stripped of
                  Left d  -> (d : ds, rs)
                  Right r -> (ds, r : rs)

parseRuleLine :: FilePath -> Int -> String -> Either Diagnostic SchemaRule
parseRuleLine path lineNo line =
  let (body, desc) = splitDesc line
  in case break (== ':') body of
       (_, []) ->
         Left Diagnostic
           { diagSeverity = Error
           , diagCode     = "S001"
           , diagFile     = path
           , diagLine     = lineNo
           , diagKey      = trim body
           , diagMessage  = "Malformed schema rule: expected KEY: <type> [modifiers]"
           , diagHint     = "Example: PORT: port required default=3000 # HTTP server port"
           }
       (rawKey, _ : rawSpec) ->
         let key = trim rawKey
             toks = words (trim rawSpec)
         in case toks of
              [] ->
                Left Diagnostic
                  { diagSeverity = Error
                  , diagCode     = "S002"
                  , diagFile     = path
                  , diagLine     = lineNo
                  , diagKey      = key
                  , diagMessage  = "Missing type annotation for '" ++ key ++ "'"
                  , diagHint     = "Specify one of: string, int, port, bool, url, email, uuid, duration, enum(a,b), json, secret"
                  }
              (tyTok : mods) ->
                case parseValueType tyTok of
                  Nothing ->
                    Left Diagnostic
                      { diagSeverity = Error
                      , diagCode     = "S003"
                      , diagFile     = path
                      , diagLine     = lineNo
                      , diagKey      = key
                      , diagMessage  = "Unknown type '" ++ tyTok ++ "'"
                      , diagHint     = "Supported types: string, int, port, bool, url, email, uuid, duration, enum(a,b), json, secret"
                      }
                  Just ty ->
                    let baseRule = SchemaRule
                          { ruleKey      = key
                          , ruleType     = ty
                          , ruleRequired = False
                          , ruleSecret   = ty == TySecret
                          , ruleDefault  = Nothing
                          , ruleMin      = Nothing
                          , ruleMax      = Nothing
                          , ruleDesc     = trim desc
                          }
                    in Right (foldl applyModifier baseRule mods)

splitDesc :: String -> (String, String)
splitDesc s =
  case break (== '#') s of
    (b, [])      -> (trim b, "")
    (b, _ : d)   -> (trim b, trim d)

applyModifier :: SchemaRule -> String -> SchemaRule
applyModifier r "required" = r { ruleRequired = True }
applyModifier r "optional" = r { ruleRequired = False }
applyModifier r "secret"   = r { ruleSecret = True }
applyModifier r tok
  | "default=" `isPrefixOf` tok = r { ruleDefault = Just (drop 8 tok) }
  | "min=" `isPrefixOf` tok     = r { ruleMin = readMaybe (drop 4 tok) }
  | "max=" `isPrefixOf` tok     = r { ruleMax = readMaybe (drop 4 tok) }
  | otherwise                   = r

parseValueType :: String -> Maybe ValueType
parseValueType s =
  let low = map toLower s
  in case low of
       "string"   -> Just TyString
       "str"      -> Just TyString
       "int"      -> Just TyInt
       "integer"  -> Just TyInt
       "port"     -> Just TyPort
       "bool"     -> Just TyBool
       "boolean"  -> Just TyBool
       "url"      -> Just TyUrl
       "uri"      -> Just TyUrl
       "email"    -> Just TyEmail
       "uuid"     -> Just TyUuid
       "duration" -> Just TyDuration
       "json"     -> Just TyJson
       "secret"   -> Just TySecret
       _ | "enum(" `isPrefixOf` low && ")" `isSuffixOf` low ->
             let inner = take (length s - 6) (drop 5 s)
                 vals = filter (not . null) . map trim . splitComma $ inner
             in if null vals then Nothing else Just (TyEnum vals)
         | otherwise -> Nothing

splitComma :: String -> [String]
splitComma "" = []
splitComma s =
  case break (== ',') s of
    (a, [])     -> [a]
    (a, _ : bs) -> a : splitComma bs

-- | Validate an EnvFile against a Schema contract.
validateEnvAgainstSchema :: Schema -> EnvFile -> [Diagnostic]
validateEnvAgainstSchema (Schema rules) env =
  missingDiags ++ entryDiags ++ unknownDiags
  where
    entries = envEntries env
    entryMap = map (\e -> (entryKey e, e)) entries
    ruleKeys = map ruleKey rules

    missingDiags =
      [ Diagnostic
          { diagSeverity = Error
          , diagCode     = "V001"
          , diagFile     = envPath env
          , diagLine     = 0
          , diagKey      = ruleKey r
          , diagMessage  = "Missing required variable '" ++ ruleKey r ++ "' (" ++ valueTypeText (ruleType r) ++ ")"
          , diagHint     = case ruleDefault r of
                             Just d  -> "Define " ++ ruleKey r ++ "=" ++ d ++ " or mark as optional."
                             Nothing -> "Add " ++ ruleKey r ++ " to " ++ envName env ++ "."
          }
      | r <- rules
      , ruleRequired r
      , lookup (ruleKey r) entryMap == Nothing
      ]

    entryDiags = concatMap validateEntry rules

    validateEntry r =
      case lookup (ruleKey r) entryMap of
        Nothing -> []
        Just e  ->
          let v = entryValue e
              typeErr =
                if not (valueMatchesType (ruleType r) v)
                  then [ Diagnostic
                           { diagSeverity = Error
                           , diagCode     = "V002"
                           , diagFile     = envPath env
                           , diagLine     = entryLine e
                           , diagKey      = entryKey e
                           , diagMessage  = "Expected " ++ valueTypeText (ruleType r) ++ " for '" ++ entryKey e ++ "', got '" ++ safeShow r v ++ "'"
                           , diagHint     = "Update the value to match type " ++ valueTypeText (ruleType r) ++ "."
                           }
                       ]
                  else []
              rangeErr = checkRange env r e
          in typeErr ++ rangeErr

    unknownDiags =
      [ Diagnostic
          { diagSeverity = Info
          , diagCode     = "V003"
          , diagFile     = envPath env
          , diagLine     = entryLine e
          , diagKey      = entryKey e
          , diagMessage  = "Variable '" ++ entryKey e ++ "' is not declared in schema"
          , diagHint     = "Add '" ++ entryKey e ++ "' to your .env.schema or remove it if unused."
          }
      | e <- entries
      , entryKey e `notElem` ruleKeys
      ]

safeShow :: SchemaRule -> String -> String
safeShow r v
  | ruleSecret r && length v > 4 = "***"
  | otherwise = v

checkRange :: EnvFile -> SchemaRule -> EnvEntry -> [Diagnostic]
checkRange env r e =
  case ruleType r of
    TyInt  -> checkIntRange
    TyPort -> checkIntRange
    _      -> []
  where
    checkIntRange =
      case readMaybe (entryValue e) :: Maybe Int of
        Nothing -> []
        Just n  ->
          let tooLow = case ruleMin r of
                         Just lo | n < lo ->
                           [ Diagnostic Warning "V004" (envPath env) (entryLine e) (entryKey e)
                               ("Value " ++ show n ++ " is below minimum " ++ show lo)
                               ("Set " ++ entryKey e ++ " >= " ++ show lo ++ ".") ]
                         _ -> []
              tooHigh = case ruleMax r of
                          Just hi | n > hi ->
                            [ Diagnostic Warning "V005" (envPath env) (entryLine e) (entryKey e)
                                ("Value " ++ show n ++ " exceeds maximum " ++ show hi)
                                ("Set " ++ entryKey e ++ " <= " ++ show hi ++ ".") ]
                          _ -> []
          in tooLow ++ tooHigh

-- | Check whether a string value conforms to a ValueType.
valueMatchesType :: ValueType -> String -> Bool
valueMatchesType TyString _ = True
valueMatchesType TySecret v = not (null v)
valueMatchesType TyInt v    = case readMaybe v :: Maybe Int of
                                Just _  -> True
                                Nothing -> False
valueMatchesType TyPort v   = case readMaybe v :: Maybe Int of
                                Just n  -> n >= 1 && n <= 65535
                                Nothing -> False
valueMatchesType TyBool v   = map toLower v `elem` ["true", "false", "1", "0", "yes", "no"]
valueMatchesType TyUrl v    =
  any (`isPrefixOf` map toLower v) ["http://", "https://", "postgres://", "postgresql://", "redis://", "rediss://", "mongodb://", "amqp://", "ws://", "wss://"]
valueMatchesType TyEmail v  =
  case break (== '@') v of
    (local, '@' : domain) -> not (null local) && '.' `elem` domain && not (null (tail (dropWhile (/= '.') domain)))
    _ -> False
valueMatchesType TyUuid v   =
  length v == 36
    && all (\(i, c) -> if i `elem` [8, 13, 18, 23] then c == '-' else isHex c) (zip [0 :: Int ..] v)
  where
    isHex c = isDigit c || (toLower c >= 'a' && toLower c <= 'f')
valueMatchesType TyDuration v =
  case span isDigit v of
    (digits, unit) -> not (null digits) && unit `elem` ["ms", "s", "m", "h", "d"]
valueMatchesType (TyEnum vals) v = v `elem` vals
valueMatchesType TyJson v =
  let t = trim v
  in (not (null t)) && ((head t == '{' && last t == '}') || (head t == '[' && last t == ']'))
