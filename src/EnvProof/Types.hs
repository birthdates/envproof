module EnvProof.Types
  ( Severity (..)
  , EnvEntry (..)
  , EnvFile (..)
  , ValueType (..)
  , SchemaRule (..)
  , Schema (..)
  , Diagnostic (..)
  , DriftKind (..)
  , DriftItem (..)
  , GraphEdge (..)
  , InterpolationResult (..)
  , AnalysisReport (..)
  , severityRank
  , severityText
  , valueTypeText
  , driftKindText
  ) where

data Severity
  = Info
  | Warning
  | Error
  deriving (Eq, Ord, Show, Read)

severityRank :: Severity -> Int
severityRank Info    = 0
severityRank Warning = 1
severityRank Error   = 2

severityText :: Severity -> String
severityText Info    = "info"
severityText Warning = "warning"
severityText Error   = "error"

data EnvEntry = EnvEntry
  { entryKey      :: String
  , entryValue    :: String
  , entryRawValue :: String
  , entryLine     :: Int
  , entryExported :: Bool
  , entryQuoted   :: Bool
  } deriving (Eq, Show)

data EnvFile = EnvFile
  { envPath    :: FilePath
  , envName    :: String
  , envEntries :: [EnvEntry]
  } deriving (Eq, Show)

data ValueType
  = TyString
  | TyInt
  | TyPort
  | TyBool
  | TyUrl
  | TyEmail
  | TyUuid
  | TyDuration
  | TyEnum [String]
  | TyJson
  | TySecret
  deriving (Eq, Show)

valueTypeText :: ValueType -> String
valueTypeText TyString      = "string"
valueTypeText TyInt         = "int"
valueTypeText TyPort        = "port"
valueTypeText TyBool        = "bool"
valueTypeText TyUrl         = "url"
valueTypeText TyEmail       = "email"
valueTypeText TyUuid        = "uuid"
valueTypeText TyDuration    = "duration"
valueTypeText (TyEnum vals) = "enum(" ++ joinComma vals ++ ")"
valueTypeText TyJson        = "json"
valueTypeText TySecret      = "secret"

joinComma :: [String] -> String
joinComma []     = ""
joinComma [x]    = x
joinComma (x:xs) = x ++ "," ++ joinComma xs

data SchemaRule = SchemaRule
  { ruleKey      :: String
  , ruleType     :: ValueType
  , ruleRequired :: Bool
  , ruleSecret   :: Bool
  , ruleDefault  :: Maybe String
  , ruleMin      :: Maybe Int
  , ruleMax      :: Maybe Int
  , ruleDesc     :: String
  } deriving (Eq, Show)

newtype Schema = Schema
  { schemaRules :: [SchemaRule]
  } deriving (Eq, Show)

data Diagnostic = Diagnostic
  { diagSeverity :: Severity
  , diagCode     :: String
  , diagFile     :: FilePath
  , diagLine     :: Int
  , diagKey      :: String
  , diagMessage  :: String
  , diagHint     :: String
  } deriving (Eq, Show)

data DriftKind
  = DriftMissing
  | DriftExtra
  | DriftChanged
  | DriftTypeMismatch
  deriving (Eq, Show)

driftKindText :: DriftKind -> String
driftKindText DriftMissing      = "missing"
driftKindText DriftExtra        = "extra"
driftKindText DriftChanged      = "changed"
driftKindText DriftTypeMismatch = "type-mismatch"

data DriftItem = DriftItem
  { driftKey       :: String
  , driftKind      :: DriftKind
  , driftBaseEnv   :: String
  , driftTargetEnv :: String
  , driftBaseVal   :: Maybe String
  , driftTargetVal :: Maybe String
  } deriving (Eq, Show)

data GraphEdge = GraphEdge
  { edgeFrom :: String
  , edgeTo   :: String
  } deriving (Eq, Show)

data InterpolationResult = InterpolationResult
  { interpExpanded :: [(String, String)]
  , interpEdges    :: [GraphEdge]
  , interpCycles   :: [[String]]
  , interpUnresolved :: [(String, String)]
  } deriving (Eq, Show)

data AnalysisReport = AnalysisReport
  { reportSchema      :: Maybe Schema
  , reportEnvFiles    :: [EnvFile]
  , reportDiagnostics :: [Diagnostic]
  , reportDrift       :: [DriftItem]
  , reportGraph       :: InterpolationResult
  } deriving (Eq, Show)
