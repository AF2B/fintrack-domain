# fintrack-domain

What the services of the FinTrack platform share, in Haskell: the vocabulary of
money and dates, and the ground that every HTTP service stands on.

[![Quality](https://github.com/AF2B/fintrack-domain/actions/workflows/quality.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/quality.yml)
[![Tests](https://github.com/AF2B/fintrack-domain/actions/workflows/test.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/test.yml)
[![Documentation](https://github.com/AF2B/fintrack-domain/actions/workflows/docs.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/docs.yml)
[![Security](https://github.com/AF2B/fintrack-domain/actions/workflows/security.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/security.yml)
[![Version](https://img.shields.io/github/v/tag/AF2B/fintrack-domain?label=version)](https://github.com/AF2B/fintrack-domain/tags)

- [Packages](#packages)
- [Architecture](#architecture)
- [Rules](#rules)
- [Development](#development)
- [Versions](#versions)

## Packages

`domain/` is the package **fintrack-domain**. It is pure: no I/O, no clock, no
global state.

| Module | What it holds |
|---|---|
| `FinTrack.Money` | amounts in cents, exact split, proportions in basis points |
| `FinTrack.Calendar` | days and months without a time zone |
| `FinTrack.Category` | 22 built-in categories, and the custom ones |
| `FinTrack.Direction` | money that comes in or goes out |
| `FinTrack.Table` | reads spreadsheets and statements: `.xlsx`, `.xlsm`, `.xls`, `.ods`, `.ofx`, `.csv`, `.tsv`, `.txt` |
| `FinTrack.Table.Header` | finds the columns of a file by their names |
| `FinTrack.Table.Writing` | writes `.xlsx` files |

`service/` is the package **fintrack-service**: what a service needs around its own
rules.

| Module | What it holds |
|---|---|
| `FinTrack.Service.Program` | the commands `serve`, `migrate` and `version` of a service |
| `FinTrack.Service.Settings` | settings from the environment, checked at the start |
| `FinTrack.Service.Http` | routes as types, limits of size, owner, request ID and RFC 9457 errors |
| `FinTrack.Service.Database` | PostgreSQL: pool, transactions and queries in batches |
| `FinTrack.Service.Migration` | migrations inside one transaction |
| `FinTrack.Service.Client` | calls between services, with a time limit |
| `FinTrack.Service.Log`, `Metrics`, `Report` | JSON lines, Prometheus and error reports |
| `FinTrack.Service.Testing` | asks a whole service for something in a test; it is the library `testing` |

## Architecture

An arrow means "imports". The rules of a service know nothing about HTTP or about
the database.

```mermaid
flowchart LR
  services["ledger, goals, reporting,<br/>coupons, gateway"] --> service["fintrack-service"]
  services --> domain["fintrack-domain"]
  service --> domain
  subgraph domain_modules [fintrack-domain]
    direction LR
    table["Table"] --> money["Money"] & calendar["Calendar"]
    category["Category"]
    direction_module["Direction"]
  end
  domain --- domain_modules
```

What happens to a request before it reaches a route, and after it:

```mermaid
flowchart TD
  start([Request]) --> identify["Its ID is kept, or a new one is made"]
  identify --> observe["Its duration starts to count"]
  observe --> route{{"Does the route exist?"}}
  route -->|no| missing(["404 not_found"])
  route -->|yes| limit{{"Do the owner and the size<br/>of the body fit?"}}
  limit -->|no| refused(["400 or 413"])
  limit -->|yes| action["The service acts,<br/>within the time limit"]
  action --> answer([Answer])
  action -->|an expected failure| problem(["Problem with a stable code"])
  action -->|an exception| broken(["500, and the log keeps the cause"])
```

How `FinTrack.Table` finds out what a file is. The name does not count, because banks give
the name `.xls` to a page or to a text:

```mermaid
flowchart TD
  start(["Content of the file"]) --> signature{{"How does it start?"}}
  signature -->|zip| parts{{"Has a content.xml?"}}
  parts -->|no| new["Excel since 2007<br/>.xlsx, .xlsm"]
  parts -->|yes| document["LibreOffice<br/>.ods"]
  signature -->|compound file| old["Excel 97 to 2003<br/>.xls"]
  signature -->|anything else| encoding["Encoding: UTF-8, UTF-16<br/>or Windows-1252"]
  encoding --> mark{{"Has the mark of an OFX?"}}
  mark -->|yes| statement["Statement of a bank<br/>.ofx"]
  mark -->|no| tag{{"Starts with a tag?"}}
  tag -->|yes| page["Table of a page"]
  tag -->|no| separated["Text: the separator is the one<br/>that divides the most lines alike"]
  new & old & document & statement & page & separated --> sheets(["Visible sheets,<br/>with the lines that have content"])
```

How `Money.split` divides an amount without losing a cent:

```mermaid
flowchart TD
  start(["R$ 100,00 in 3 parts"]) --> enough{{"At least one cent<br/>for each part?"}}
  enough -->|no| refused([The split is refused])
  enough -->|yes| down["Every part is rounded down<br/>R$ 33,33"]
  down --> last["The last one is what is left<br/>100,00 - 2 x 33,33 = 33,34"]
  last --> parts(["33,33 + 33,33 + 33,34"])
```

## Rules

- **Money is never a float.** `Money.split` gives the difference to the last part, so
  the parts always add up to the total.
- **A day that does not exist becomes the last one of the month**: January 31
  plus one month is February 28 or 29.
- **A spreadsheet is never guessed in silence.** `1.234` is a thousand unless its
  column shows otherwise, and `04/05` is the fourth of May unless some date of the
  column only makes sense with the month first. What stays unclear is refused, and
  no amount is rounded.

## Development

It needs GHC 9.12.4 and cabal 3.16 ([ghcup](https://www.haskell.org/ghcup/)),
`fourmolu`, `hlint`, Docker and the library of PostgreSQL (`libpq-dev` on Ubuntu,
`postgresql-libs` on Arch).

Run `make` to list the targets. `make ci` runs what the pipelines run.

| Pipeline | What it does |
|---|---|
| [Quality](.github/workflows/quality.yml) | format and lint |
| [Tests](.github/workflows/test.yml) | build without warnings and every test, with a real PostgreSQL |
| [Documentation](.github/workflows/docs.yml) | reference of every public name, and links |
| [Security](.github/workflows/security.yml) | secrets in the history and known vulnerabilities |

They are written once, in [`fintrack`](https://github.com/AF2B/fintrack/tree/main/.github/workflows).

## Versions

Tags are `v1`, `v2`, `v3`... The [changelog](CHANGELOG.md) says what each one
brought. A service takes a version in its `cabal.project`:

```
source-repository-package
  type:     git
  location: https://github.com/AF2B/fintrack-domain.git
  tag:      v11
  subdir:   domain service
```

Versions `v2` to `v8` were written in Go. The one before them was written in OCaml
and lives on [GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-domain).
