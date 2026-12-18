module EnvProof.Cli
  ( runCli
  ) where

import EnvProof.Drift (computeMultiDrift)
import EnvProof.Interpolate (analyzeInterpolation)
import EnvProof.Lexer (parseEnvFile)
import EnvProof.Report (renderJson, renderMarkdown, renderSarif, renderText)
import EnvProof.Schema (parseSchemaFile, validateEnvAgainstSchema)
import EnvProof.Security (scanSecurity)
import EnvProof.Types
import System.Exit (exitFailure, exitSuccess)

data Format = FmtText | FmtJson | FmtSarif | FmtMarkdown deriving (Eq)

data Options = Options
  { optSchema :: Maybe FilePath
  , optFormat :: Format
  , optFiles  :: [FilePath]
  }

runCli :: [String] -> IO ()
runCli [] = putStr usageText >> exitSuccess
runCli ("--help" : _) = putStr usageText >> exitSuccess
runCli ("-h" : _) = putStr usageText >> exitSuccess
runCli ("help" : _) = putStr usageText >> exitSuccess
runCli ("--version" : _) = putStrLn "envproof 0.1.0.0" >> exitSuccess
runCli ("version" : _) = putStrLn "envproof 0.1.0.0" >> exitSuccess
runCli ("check" : rest) = runCheck (parseOptions rest)
runCli ("diff" : rest) = runCheck (parseOptions rest)
runCli ("graph" : rest) = runCheck (parseOptions rest)
runCli args = runCheck (parseOptions args)

parseOptions :: [String] -> Options
parseOptions = go (Options Nothing FmtText [])
  where
    go opts [] = opts { optFiles = reverse (optFiles opts) }
    go opts ("--schema" : p : xs) = go (opts { optSchema = Just p }) xs
    go opts ("--format" : f : xs) =
      let fmt = case f of
                  "json"     -> FmtJson
                  "sarif"    -> FmtSarif
                  "markdown" -> FmtMarkdown
                  "md"       -> FmtMarkdown
                  _          -> FmtText
      in go (opts { optFormat = fmt }) xs
    go opts (x : xs) = go (opts { optFiles = x : optFiles opts }) xs

runCheck :: Options -> IO ()
runCheck opts
  | null (optFiles opts) = do
      putStrLn "Error: no .env files provided.\n"
      putStr usageText
      exitFailure
  | otherwise = do
      mSchema <- case optSchema opts of
        Nothing -> pure (Right Nothing)
        Just sp -> fmap Just <$> parseSchemaFile sp
      schemaVal <- case mSchema of
        Left ds -> do
          mapM_ (putStrLn . diagMessage) ds
          exitFailure
        Right s -> pure s

      parsed <- mapM parseEnvFile (optFiles opts)
      let parseErrs = concat [ds | Left ds <- parsed]
          envFiles  = [ef | Right ef <- parsed]

      let schemaDiags = case schemaVal of
                          Nothing -> []
                          Just sc -> concatMap (validateEnvAgainstSchema sc) envFiles
          secDiags    = concatMap scanSecurity envFiles
          graphRes    = case envFiles of
                          []    -> InterpolationResult [] [] [] []
                          (f:_) -> analyzeInterpolation f
          cycleDiags  =
            [ Diagnostic Error "G001" (envPath (head envFiles)) 0 (head cyc)
                ("Circular variable interpolation detected: " ++ unwords cyc)
                "Break the cycle so interpolation forms a directed acyclic graph."
            | cyc <- interpCycles graphRes
            , not (null cyc)
            ]
          driftItems  = computeMultiDrift envFiles
          report      = AnalysisReport schemaVal envFiles (parseErrs ++ schemaDiags ++ secDiags ++ cycleDiags) driftItems graphRes

      putStr $ case optFormat opts of
        FmtText     -> renderText report
        FmtJson     -> renderJson report
        FmtSarif    -> renderSarif report
        FmtMarkdown -> renderMarkdown report

      let hasErrors = any (\d -> diagSeverity d == Error) (reportDiagnostics report)
      if hasErrors && optFormat opts == FmtText
        then exitFailure
        else exitSuccess

usageText :: String
usageText = unlines
  [ "envproof — Zero-dependency .env contract validator, drift detector & secret scanner"
  , ""
  , "Usage:"
  , "  envproof check [--schema FILE] [--format text|json|sarif|markdown] <env-file>..."
  , "  envproof diff  [--format text|json|markdown] <base-env> <target-env>..."
  , "  envproof graph [--format json|text] <env-file>"
  , "  envproof version"
  , "  envproof help"
  ]
