module EnvProof.Security
  ( scanSecurity
  ) where

import Data.Char (toLower)
import Data.List (isInfixOf, isPrefixOf)
import EnvProof.Types

-- | Scan an EnvFile for leaked secrets, weak defaults, and unsafe production values.
scanSecurity :: EnvFile -> [Diagnostic]
scanSecurity env = concatMap (checkEntry env) (envEntries env)

checkEntry :: EnvFile -> EnvEntry -> [Diagnostic]
checkEntry env e =
  let k = entryKey e
      v = entryValue e
      lowKey = map toLower k
      lowVal = map toLower v
      isProd = "prod" `isInfixOf` map toLower (envName env)
      mkDiag sev code msg hint =
        Diagnostic sev code (envPath env) (entryLine e) k msg hint

      secretHits = concat
        [ [ mkDiag Error "SEC001"
              "Possible AWS Access Key ID detected"
              "Rotate this key immediately and load it from a secrets manager."
          | "AKIA" `isPrefixOf` v && length v >= 16 ]
        , [ mkDiag Error "SEC002"
              "Possible GitHub personal access token detected"
              "Revoke this token and inject it via CI/CD secrets."
          | any (`isPrefixOf` v) ["ghp_", "gho_", "ghu_", "ghs_", "github_pat_"] ]
        , [ mkDiag Error "SEC003"
              "Possible Stripe live API key detected"
              "Use a test key for local development and store live keys in a vault."
          | "sk_live_" `isPrefixOf` v || "rk_live_" `isPrefixOf` v ]
        , [ mkDiag Error "SEC004"
              "Private key material embedded in .env file"
              "Store private keys outside .env files and mount them as read-only secrets."
          | "BEGIN " `isInfixOf` v && "PRIVATE KEY" `isInfixOf` v ]
        , [ mkDiag Warning "SEC005"
              "Possible JWT token hardcoded in .env"
              "Avoid committing static JWT tokens; generate ephemeral tokens at runtime."
          | "eyJ" `isPrefixOf` v && length (filter (== '.') v) == 2 && length v > 40 ]
        ]

      weakSecretHits =
        [ mkDiag Warning "SEC006"
            ("Weak or placeholder secret detected for '" ++ k ++ "'")
            "Replace placeholder credentials with a cryptographically random value."
        | isSecretKey lowKey
        , lowVal `elem` ["secret", "password", "changeme", "admin", "123456", "test", "dev", "todo", "replace_me", "your-secret-here"]
        ]

      prodLocalhostHits =
        [ mkDiag Warning "SEC007"
            ("Production environment references localhost in '" ++ k ++ "'")
            "Point production configuration to the managed service hostname."
        | isProd
        , any (`isInfixOf` lowVal) ["localhost", "127.0.0.1", "0.0.0.0"]
        , any (`isInfixOf` lowKey) ["url", "host", "endpoint", "origin", "dsn"]
        ]

      prodDebugHits =
        [ mkDiag Warning "SEC008"
            ("Debug mode appears enabled in production ('" ++ k ++ "=" ++ v ++ "')")
            "Set DEBUG=false in production environments to avoid leaking stack traces."
        | isProd
        , lowKey `elem` ["debug", "app_debug", "enable_debug"]
        , lowVal `elem` ["true", "1", "yes"]
        ]
  in secretHits ++ weakSecretHits ++ prodLocalhostHits ++ prodDebugHits

isSecretKey :: String -> Bool
isSecretKey lk = any (`isInfixOf` lk) ["secret", "password", "passwd", "token", "api_key", "apikey", "private_key"]
