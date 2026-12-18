module EnvProof.Report
  ( renderText
  , renderJson
  , renderSarif
  , renderMarkdown
  , jsonEscape
  ) where

import Data.List (intercalate)
import EnvProof.Types

-- | Render a clean ANSI-friendly terminal report.
renderText :: AnalysisReport -> String
renderText report =
  let diags  = reportDiagnostics report
      drifts = reportDrift report
      graph  = reportGraph report
      errs   = length [d | d <- diags, diagSeverity d == Error]
      warns  = length [d | d <- diags, diagSeverity d == Warning]
      infos  = length [d | d <- diags, diagSeverity d == Info]
      header =
        [ "envproof analysis report"
        , "========================"
        , "Environments : " ++ intercalate ", " (map envName (reportEnvFiles report))
        , "Diagnostics  : " ++ show errs ++ " error(s), " ++ show warns ++ " warning(s), " ++ show infos ++ " info"
        , "Drift items  : " ++ show (length drifts)
        , "Graph edges  : " ++ show (length (interpEdges graph)) ++ ", cycles: " ++ show (length (interpCycles graph))
        , ""
        ]
      diagLines =
        if null diags
          then ["[OK] No diagnostics reported."]
          else "Diagnostics:" : map formatDiag diags
      driftLines =
        if null drifts
          then []
          else "" : "Cross-environment drift:" : map formatDrift drifts
      cycleLines =
        if null (interpCycles graph)
          then []
          else "" : "Interpolation cycles:" : map (\c -> "  ! " ++ intercalate " -> " c) (interpCycles graph)
  in unlines (header ++ diagLines ++ driftLines ++ cycleLines)

formatDiag :: Diagnostic -> String
formatDiag d =
  let tag = case diagSeverity d of
              Error   -> "ERROR  "
              Warning -> "WARN   "
              Info    -> "INFO   "
      loc = diagFile d ++ if diagLine d > 0 then ":" ++ show (diagLine d) else ""
  in "  [" ++ tag ++ "] " ++ diagCode d ++ " " ++ loc ++ " (" ++ diagKey d ++ ") — " ++ diagMessage d
       ++ (if null (diagHint d) then "" else "\n            hint: " ++ diagHint d)

formatDrift :: DriftItem -> String
formatDrift item =
  "  - [" ++ driftKindText (driftKind item) ++ "] " ++ driftKey item
    ++ " (" ++ driftBaseEnv item ++ " -> " ++ driftTargetEnv item ++ ")"

-- | Render a Markdown summary report.
renderMarkdown :: AnalysisReport -> String
renderMarkdown report =
  let diags = reportDiagnostics report
      drifts = reportDrift report
      header =
        [ "# envproof Report"
        , ""
        , "**Environments:** " ++ intercalate ", " (map (\e -> "`" ++ envName e ++ "`") (reportEnvFiles report))
        , ""
        , "| Severity | Code | File | Key | Message |"
        , "|---|---|---|---|---|"
        ]
      diagRows = map (\d ->
        "| " ++ severityText (diagSeverity d) ++ " | `" ++ diagCode d ++ "` | `" ++ diagFile d ++ ":" ++ show (diagLine d)
          ++ "` | `" ++ diagKey d ++ "` | " ++ diagMessage d ++ " |") diags
      driftSection =
        if null drifts
          then []
          else
            [ ""
            , "## Drift Matrix"
            , ""
            , "| Kind | Key | Baseline | Target |"
            , "|---|---|---|---|"
            ] ++ map (\i ->
              "| " ++ driftKindText (driftKind i) ++ " | `" ++ driftKey i ++ "` | `"
                ++ driftBaseEnv i ++ "` | `" ++ driftTargetEnv i ++ "` |") drifts
  in unlines (header ++ diagRows ++ driftSection)

-- | Render JSON output for the interactive web studio and CI tooling.
renderJson :: AnalysisReport -> String
renderJson report =
  "{\n"
    ++ "  \"summary\": {\n"
    ++ "    \"errors\": " ++ show errs ++ ",\n"
    ++ "    \"warnings\": " ++ show warns ++ ",\n"
    ++ "    \"info\": " ++ show infos ++ ",\n"
    ++ "    \"driftCount\": " ++ show (length (reportDrift report)) ++ ",\n"
    ++ "    \"edgeCount\": " ++ show (length (interpEdges (reportGraph report))) ++ ",\n"
    ++ "    \"cycleCount\": " ++ show (length (interpCycles (reportGraph report))) ++ "\n"
    ++ "  },\n"
    ++ "  \"environments\": [\n"
    ++ intercalate ",\n" (map envToJson (reportEnvFiles report))
    ++ "\n  ],\n"
    ++ "  \"diagnostics\": [\n"
    ++ intercalate ",\n" (map diagToJson (reportDiagnostics report))
    ++ "\n  ],\n"
    ++ "  \"drift\": [\n"
    ++ intercalate ",\n" (map driftToJson (reportDrift report))
    ++ "\n  ],\n"
    ++ "  \"graph\": " ++ graphToJson (reportGraph report) ++ "\n"
    ++ "}\n"
  where
    diags = reportDiagnostics report
    errs  = length [d | d <- diags, diagSeverity d == Error]
    warns = length [d | d <- diags, diagSeverity d == Warning]
    infos = length [d | d <- diags, diagSeverity d == Info]

envToJson :: EnvFile -> String
envToJson env =
  "    {\"name\": " ++ jstr (envName env)
    ++ ", \"path\": " ++ jstr (envPath env)
    ++ ", \"entryCount\": " ++ show (length (envEntries env))
    ++ ", \"entries\": ["
    ++ intercalate ", " (map entryToJson (envEntries env))
    ++ "]}"

entryToJson :: EnvEntry -> String
entryToJson e =
  "{\"key\": " ++ jstr (entryKey e)
    ++ ", \"value\": " ++ jstr (entryValue e)
    ++ ", \"line\": " ++ show (entryLine e) ++ "}"

diagToJson :: Diagnostic -> String
diagToJson d =
  "    {\"severity\": " ++ jstr (severityText (diagSeverity d))
    ++ ", \"code\": " ++ jstr (diagCode d)
    ++ ", \"file\": " ++ jstr (diagFile d)
    ++ ", \"line\": " ++ show (diagLine d)
    ++ ", \"key\": " ++ jstr (diagKey d)
    ++ ", \"message\": " ++ jstr (diagMessage d)
    ++ ", \"hint\": " ++ jstr (diagHint d) ++ "}"

driftToJson :: DriftItem -> String
driftToJson i =
  "    {\"key\": " ++ jstr (driftKey i)
    ++ ", \"kind\": " ++ jstr (driftKindText (driftKind i))
    ++ ", \"baseEnv\": " ++ jstr (driftBaseEnv i)
    ++ ", \"targetEnv\": " ++ jstr (driftTargetEnv i)
    ++ ", \"baseVal\": " ++ jmaybe (driftBaseVal i)
    ++ ", \"targetVal\": " ++ jmaybe (driftTargetVal i) ++ "}"

graphToJson :: InterpolationResult -> String
graphToJson g =
  "{\"edges\": ["
    ++ intercalate ", " [ "{\"from\": " ++ jstr (edgeFrom e) ++ ", \"to\": " ++ jstr (edgeTo e) ++ "}" | e <- interpEdges g ]
    ++ "], \"cycles\": ["
    ++ intercalate ", " [ "[" ++ intercalate ", " (map jstr c) ++ "]" | c <- interpCycles g ]
    ++ "], \"unresolved\": ["
    ++ intercalate ", " [ "{\"key\": " ++ jstr k ++ ", \"ref\": " ++ jstr r ++ "}" | (k, r) <- interpUnresolved g ]
    ++ "]}"

-- | Render SARIF v2.1.0 for GitHub Code Scanning.
renderSarif :: AnalysisReport -> String
renderSarif report =
  "{\n"
    ++ "  \"$schema\": \"https://raw.githubusercontent.com/oasis-tcs/sarif-spec/master/Schemata/sarif-schema-2.1.0.json\",\n"
    ++ "  \"version\": \"2.1.0\",\n"
    ++ "  \"runs\": [{\n"
    ++ "    \"tool\": {\"driver\": {\"name\": \"envproof\", \"version\": \"0.1.0\", \"informationUri\": \"https://github.com/birthdates/envproof\"}},\n"
    ++ "    \"results\": [\n"
    ++ intercalate ",\n" (map sarifResult (reportDiagnostics report))
    ++ "\n    ]\n"
    ++ "  }]\n"
    ++ "}\n"

sarifResult :: Diagnostic -> String
sarifResult d =
  let lvl = case diagSeverity d of
              Error   -> "error"
              Warning -> "warning"
              Info    -> "note"
      line = max 1 (diagLine d)
  in "      {\"ruleId\": " ++ jstr (diagCode d)
       ++ ", \"level\": " ++ jstr lvl
       ++ ", \"message\": {\"text\": " ++ jstr (diagMessage d) ++ "}"
       ++ ", \"locations\": [{\"physicalLocation\": {\"artifactLocation\": {\"uri\": " ++ jstr (diagFile d)
       ++ "}, \"region\": {\"startLine\": " ++ show line ++ "}}}]}"

jstr :: String -> String
jstr s = "\"" ++ jsonEscape s ++ "\""

jmaybe :: Maybe String -> String
jmaybe Nothing  = "null"
jmaybe (Just s) = jstr s

-- | Escape a string for safe inclusion inside JSON double quotes.
jsonEscape :: String -> String
jsonEscape [] = []
jsonEscape ('"' : cs)  = "\\\"" ++ jsonEscape cs
jsonEscape ('\\' : cs) = "\\\\" ++ jsonEscape cs
jsonEscape ('\n' : cs) = "\\n"  ++ jsonEscape cs
jsonEscape ('\r' : cs) = "\\r"  ++ jsonEscape cs
jsonEscape ('\t' : cs) = "\\t"  ++ jsonEscape cs
jsonEscape (c : cs)    = c      : jsonEscape cs
