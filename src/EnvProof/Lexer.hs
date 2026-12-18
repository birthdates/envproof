module EnvProof.Lexer
  ( parseEnvContent
  , parseEnvFile
  , trim
  , envNameFromPath
  ) where

import Data.Char (isSpace)
import EnvProof.Types

-- | Trim leading and trailing whitespace.
trim :: String -> String
trim = dropWhile isSpace . reverse . dropWhile isSpace . reverse

-- | Derive a friendly environment name from a file path.
envNameFromPath :: FilePath -> String
envNameFromPath path =
  let base = reverse . takeWhile (\c -> c /= '/' && c /= '\\') . reverse $ path
  in if null base then path else base

-- | Parse a .env file from disk.
parseEnvFile :: FilePath -> IO (Either [Diagnostic] EnvFile)
parseEnvFile path = do
  content <- readFile path
  pure (parseEnvContent path content)

-- | Parse .env file content into an EnvFile or list of syntax diagnostics.
parseEnvContent :: FilePath -> String -> Either [Diagnostic] EnvFile
parseEnvContent path content =
  let ls = zip [1 ..] (lines content)
      (diags, entries) = foldr step ([], []) ls
  in if null diags
       then Right (EnvFile path (envNameFromPath path) entries)
       else Left diags
  where
    step (lineNo, rawLine) (ds, es) =
      let stripped = trim rawLine
      in if null stripped || head stripped == '#'
           then (ds, es)
           else case parseLine path lineNo stripped of
                  Left d  -> (d : ds, es)
                  Right e -> (ds, e : es)

parseLine :: FilePath -> Int -> String -> Either Diagnostic EnvEntry
parseLine path lineNo line =
  let (exported, rest) = stripExport line
  in case break (== '=') rest of
       (_, []) ->
         Left Diagnostic
           { diagSeverity = Error
           , diagCode     = "E001"
           , diagFile     = path
           , diagLine     = lineNo
           , diagKey      = trim rest
           , diagMessage  = "Malformed line: expected KEY=VALUE"
           , diagHint     = "Add an '=' separating the variable name and value, or comment out the line with '#'."
           }
       (rawKey, _ : rawVal) ->
         let key = trim rawKey
         in if not (isValidKey key)
              then Left Diagnostic
                { diagSeverity = Error
                , diagCode     = "E002"
                , diagFile     = path
                , diagLine     = lineNo
                , diagKey      = key
                , diagMessage  = "Invalid variable name '" ++ key ++ "'"
                , diagHint     = "Use letters, digits, and underscores, starting with a letter or underscore."
                }
              else let valTrimmed = trim rawVal
                       (val, quoted) = unquote valTrimmed
                   in Right EnvEntry
                        { entryKey      = key
                        , entryValue    = val
                        , entryRawValue = valTrimmed
                        , entryLine     = lineNo
                        , entryExported = exported
                        , entryQuoted   = quoted
                        }

stripExport :: String -> (Bool, String)
stripExport s =
  case words s of
    ("export" : _) -> (True, trim (drop 6 s))
    _              -> (False, s)

isValidKey :: String -> Bool
isValidKey []     = False
isValidKey (c:cs) = isStartChar c && all isKeyChar cs
  where
    isStartChar x = (x >= 'A' && x <= 'Z') || (x >= 'a' && x <= 'z') || x == '_'
    isKeyChar x   = isStartChar x || (x >= '0' && x <= '9')

unquote :: String -> (String, Bool)
unquote ('"' : rest) = (unescapeDouble (stripClosing '"' rest), True)
unquote ('\'' : rest) = (stripClosing '\'' rest, True)
unquote s = (stripInlineComment s, False)

stripClosing :: Char -> String -> String
stripClosing q s =
  case reverse s of
    (lastC : revInit) | lastC == q -> reverse revInit
    _ -> s

stripInlineComment :: String -> String
stripInlineComment [] = []
stripInlineComment (' ' : '#' : _) = []
stripInlineComment ('\t' : '#' : _) = []
stripInlineComment (c : cs) = c : stripInlineComment cs

unescapeDouble :: String -> String
unescapeDouble [] = []
unescapeDouble ('\\' : 'n' : cs)  = '\n' : unescapeDouble cs
unescapeDouble ('\\' : 'r' : cs)  = '\r' : unescapeDouble cs
unescapeDouble ('\\' : 't' : cs)  = '\t' : unescapeDouble cs
unescapeDouble ('\\' : '"' : cs)  = '"'  : unescapeDouble cs
unescapeDouble ('\\' : '\\' : cs) = '\\' : unescapeDouble cs
unescapeDouble (c : cs)           = c    : unescapeDouble cs
