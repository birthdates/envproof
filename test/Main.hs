module Main (main) where

import Control.Monad (unless)
import Data.List (isInfixOf)
import EnvProof.Drift
import EnvProof.Interpolate
import EnvProof.Lexer
import EnvProof.Report
import EnvProof.Schema
import EnvProof.Security
import EnvProof.Types
import System.Exit (exitFailure)

assert :: String -> Bool -> IO ()
assert label cond = do
  unless cond $ do
    putStrLn ("FAIL: " ++ label)
    exitFailure
  putStrLn ("PASS: " ++ label)

main :: IO ()
main = do
  putStrLn "Running envproof test suite..."

  -- Lexer tests
  let envTxt = unlines
        [ "# comment line"
        , "export APP_NAME=\"envproof\""
        , "PORT=3000 # inline comment"
        , "SINGLE='hello world'"
        , "ESCAPED=\"line1\\nline2\""
        ]
  case parseEnvContent ".env" envTxt of
    Left ds -> assert ("lexer valid input (got " ++ show ds ++ ")") False
    Right ef -> do
      assert "lexer parsed 4 entries" (length (envEntries ef) == 4)
      let e0 = head (envEntries ef)
      assert "lexer strips export and quotes" (entryKey e0 == "APP_NAME" && entryValue e0 == "envproof" && entryExported e0)
      let e1 = envEntries ef !! 1
      assert "lexer strips inline comment" (entryKey e1 == "PORT" && entryValue e1 == "3000")

  case parseEnvContent ".env" "INVALID_LINE_NO_EQUALS" of
    Left ds -> assert "lexer flags missing equals" (any (\d -> diagCode d == "E001") ds)
    Right _ -> assert "lexer flags missing equals" False

  -- Schema tests
  assert "type port valid" (valueMatchesType TyPort "8080")
  assert "type port out of range" (not (valueMatchesType TyPort "70000"))
  assert "type bool valid" (valueMatchesType TyBool "true")
  assert "type url valid" (valueMatchesType TyUrl "https://example.com")
  assert "type email valid" (valueMatchesType TyEmail "dev@example.com")
  assert "type uuid valid" (valueMatchesType TyUuid "550e8400-e29b-41d4-a716-446655440000")
  assert "type duration valid" (valueMatchesType TyDuration "30s")
  assert "type enum valid" (valueMatchesType (TyEnum ["dev", "prod"]) "prod")
  assert "type enum invalid" (not (valueMatchesType (TyEnum ["dev", "prod"]) "staging"))
  assert "type json valid" (valueMatchesType TyJson "{\"ok\":true}")

  let schemaTxt = unlines
        [ "PORT: port required min=1024 max=65535 # Server port"
        , "NODE_ENV: enum(dev,staging,prod) required"
        , "API_KEY: secret required"
        ]
  case (parseSchemaContent ".env.schema" schemaTxt, parseEnvContent ".env" "PORT=80\nNODE_ENV=qa\n") of
    (Right sc, Right ef) -> do
      let ds = validateEnvAgainstSchema sc ef
      assert "schema detects missing required key" (any (\d -> diagCode d == "V001" && diagKey d == "API_KEY") ds)
      assert "schema detects enum mismatch" (any (\d -> diagCode d == "V002" && diagKey d == "NODE_ENV") ds)
      assert "schema detects min range violation" (any (\d -> diagCode d == "V004" && diagKey d == "PORT") ds)
    _ -> assert "schema parse succeeded" False

  -- Interpolation tests
  case parseEnvContent ".env" "HOST=api.local\nPORT=443\nURL=https://${HOST}:${PORT}\nA=${B}\nB=${A}\n" of
    Right ef -> do
      let res = analyzeInterpolation ef
      assert "interpolation builds edges" (length (interpEdges res) >= 2)
      assert "interpolation expands URL" (lookup "URL" (interpExpanded res) == Just "https://api.local:443")
      assert "interpolation detects cycle" (not (null (interpCycles res)))
    Left _ -> assert "interpolation input parsed" False

  -- Security tests
  case parseEnvContent ".env.production" "AWS_KEY=AKIAIOSFODNN7EXAMPLE\nDB_SECRET=changeme\nAPI_URL=http://localhost:8080\nDEBUG=true\n" of
    Right ef -> do
      let ds = scanSecurity ef
      assert "security detects AWS key" (any (\d -> diagCode d == "SEC001") ds)
      assert "security detects weak secret" (any (\d -> diagCode d == "SEC006") ds)
      assert "security detects prod localhost" (any (\d -> diagCode d == "SEC007") ds)
      assert "security detects prod debug" (any (\d -> diagCode d == "SEC008") ds)
    Left _ -> assert "security input parsed" False

  -- Drift tests
  case (parseEnvContent ".env.example" "A=1\nB=2\n", parseEnvContent ".env.prod" "A=9\nC=3\n") of
    (Right base, Right tgt) -> do
      let dr = computeDrift base tgt
      assert "drift finds missing key" (any (\i -> driftKind i == DriftMissing && driftKey i == "B") dr)
      assert "drift finds extra key" (any (\i -> driftKind i == DriftExtra && driftKey i == "C") dr)
      assert "drift finds changed key" (any (\i -> driftKind i == DriftChanged && driftKey i == "A") dr)
    _ -> assert "drift inputs parsed" False

  -- Report formatting tests
  let rep = AnalysisReport Nothing [] [] [] (InterpolationResult [] [] [] [])
  assert "json report has summary" ("\"summary\"" `isInfixOf` renderJson rep)
  assert "sarif report has version 2.1.0" ("\"2.1.0\"" `isInfixOf` renderSarif rep)
  assert "markdown report has heading" ("# envproof Report" `isInfixOf` renderMarkdown rep)

  putStrLn "All tests passed."
