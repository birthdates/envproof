# envproof

[![CI](https://github.com/birthdates/envproof/actions/workflows/ci.yml/badge.svg)](https://github.com/birthdates/envproof/actions/workflows/ci.yml)
[![License: GPL v3](https://img.shields.io/badge/License-GPLv3-blue.svg)](LICENSE)
[![Haskell: GHC2021](https://img.shields.io/badge/Haskell-GHC2021-5e5086.svg)](https://www.haskell.org/)

**`envproof`** is a zero-dependency Haskell static analyzer for `.env` files and environment configuration contracts, paired with a dark-mode interactive web studio.

![envproof studio preview](docs/preview.svg)

## Features

- **Pure Haskell (`base` only)** — Compiles in seconds on GHC 9.x with zero external Hackage dependencies.
- **Contract Validation (`.env.schema`)** — Type-checks `string`, `int`, `port`, `bool`, `url`, `email`, `uuid`, `duration`, `enum(...)`, `json`, and `secret` variables with `required`, `optional`, `min`, `max`, and `default` modifiers.
- **Cross-Environment Drift Detection** — Compares baseline and target environments (e.g., `.env.development` vs `.env.production`) to surface `missing`, `extra`, and `changed` keys.
- **Interpolation DAG & Cycle Detection** — Parses `${VAR}` and `${VAR:-default}`, builds the dependency graph, expands values topologically, and flags circular references.
- **Secret & Misconfiguration Scanner** — Detects AWS keys (`AKIA...`), GitHub tokens (`ghp_...`), Stripe live keys (`sk_live_...`), private keys, JWTs, weak placeholder secrets, `localhost` in production URLs, and `DEBUG=true` in production.
- **CI-Ready Outputs** — Export reports in ANSI text, **JSON**, **SARIF v2.1.0** (GitHub Code Scanning), or **Markdown**.
- **Interactive Web Studio** — Filterable dashboard (`web/index.html`) showing diagnostics, drift matrix, interpolation edges, and raw JSON.

## Quick Start

Run the full build, generate the demo report from `demo/`, and open the interactive web studio with one command:

```bash
make demo
```

Then visit `http://localhost:4173`.

## CLI Usage

```bash
# Validate one or more .env files against a contract schema
cabal run envproof -- check --schema demo/.env.schema demo/.env.development demo/.env.production

# Export SARIF for GitHub Code Scanning
cabal run envproof -- check --schema demo/.env.schema --format sarif demo/.env.production > results.sarif

# Export Markdown summary
cabal run envproof -- check --schema demo/.env.schema --format markdown demo/.env.development demo/.env.production

# Inspect cross-environment drift as JSON
cabal run envproof -- diff --format json demo/.env.development demo/.env.production
```

## Example `.env.schema`

```text
APP_NAME: string required # Public service identifier
NODE_ENV: enum(development,staging,production) required # Runtime environment
PORT: port required default=3000 min=1024 max=65535 # HTTP listen port
DATABASE_URL: url required # Primary PostgreSQL DSN
JWT_SECRET: secret required # Signing key for access tokens
SESSION_TTL: duration default=24h # User session lifetime
DEBUG: bool default=false # Enable verbose stack traces
```

## Running Tests

```bash
make test
```

## License

Licensed under the [GNU General Public License v3.0 (GPL-3.0)](LICENSE).
