# fintrack-domain

What the services of the FinTrack platform share, in Clojure: the vocabulary of
money and dates, and the ground that every HTTP service stands on, over the
[Borba framework](https://github.com/AF2B/be-boilerplate) and Pedestal.

[![Quality](https://github.com/AF2B/fintrack-domain/actions/workflows/quality.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/quality.yml)
[![Tests](https://github.com/AF2B/fintrack-domain/actions/workflows/test.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/test.yml)
[![Documentation](https://github.com/AF2B/fintrack-domain/actions/workflows/docs.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/docs.yml)
[![Security](https://github.com/AF2B/fintrack-domain/actions/workflows/security.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/security.yml)
[![Version](https://img.shields.io/github/v/tag/AF2B/fintrack-domain?label=version)](https://github.com/AF2B/fintrack-domain/tags)

- [Namespaces](#namespaces)
- [Architecture](#architecture)
- [Rules](#rules)
- [Development](#development)
- [Versions](#versions)

## Namespaces

The vocabulary is pure: no I/O, no clock, no global state. What is expected to go
wrong comes back as a value, the left of an Either.

| Namespace | What it holds |
|---|---|
| `fintrack.money` | amounts in cents, exact split, proportions in basis points |
| `fintrack.calendar` | days and months without a time zone |
| `fintrack.category` | 22 built-in categories, and the custom ones |
| `fintrack.direction` | money that comes in or goes out |
| `fintrack.identifier` | identifiers in the order of time, or of a place inside another one |
| `fintrack.result` | `attempt`, a `let` that stops at the first failure |
| `fintrack.table` | reads spreadsheets and statements: `.xlsx`, `.xlsm`, `.xls`, `.ods`, `.ofx`, `.csv`, `.tsv`, `.txt` |
| `fintrack.table.header` | finds the columns of a file by their names |
| `fintrack.table.writing` | writes `.xlsx` files |

The ground of a service is under `fintrack.service`: what it needs around its own
rules.

| Namespace | What it holds |
|---|---|
| `program` | the commands `serve`, `migrate` and `version` of a service |
| `settings` | settings from the environment, checked at the start |
| `component` | the clock, the metrics, the health and the answers to an error |
| `http` | what a handler takes from a request: owner, body, path and query |
| `fields`, `json`, `code`, `file`, `problem` | bodies with names and types, files, and RFC 9457 errors |
| `database` | PostgreSQL: pool, transactions and one turn for each owner |
| `migration` | migrations inside one transaction |
| `client` | calls between services, with a time limit |
| `log`, `metrics`, `report` | JSON lines, Prometheus and error reports |
| `testing` | asks a whole service for something in a test |

A service is a configuration over [the common one](resources/fintrack/service/base.edn):
its routes, its components and its settings are data.

## Architecture

An arrow means "imports". The rules of a service know nothing about HTTP or about
the database.

```mermaid
flowchart LR
  services["ledger, goals, reporting,<br/>coupons, gateway"] --> ground["fintrack.service"]
  services --> vocabulary["the vocabulary:<br/>money, calendar, category, table"]
  ground --> vocabulary
  ground --> framework["Borba framework:<br/>handlers, routes, server, SQL"]
  framework --> pedestal["Pedestal and Jetty"]
```

What happens to a request before it reaches a route, and after it:

```mermaid
flowchart TD
  start([Request]) --> observe["Its duration starts to count"]
  observe --> route{{"Does the route exist?"}}
  route -->|no| missing(["404 not_found"])
  route -->|yes| identify["Its ID is kept, or a new one is made"]
  identify --> body{{"Do the size and the form<br/>of the body fit?"}}
  body -->|no| refused(["413 or 400"])
  body -->|yes| owner{{"Does it tell its owner?"}}
  owner -->|no| unknown(["401 unauthenticated"])
  owner -->|yes| action["The service acts,<br/>within the time limit"]
  action --> answer([Answer])
  action -->|an expected failure| problem(["Problem with a stable code"])
  action -->|an exception| broken(["500, and the log keeps the cause"])
```

How `fintrack.table` finds out what a file is. The name does not count, because banks give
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

How `money/split` divides an amount without losing a cent:

```mermaid
flowchart TD
  start(["R$ 100,00 in 3 parts"]) --> enough{{"At least one cent<br/>for each part?"}}
  enough -->|no| refused([The split is refused])
  enough -->|yes| down["Every part is rounded down<br/>R$ 33,33"]
  down --> last["The last one is what is left<br/>100,00 - 2 x 33,33 = 33,34"]
  last --> parts(["33,33 + 33,33 + 33,34"])
```

## Rules

- **Money is never a float.** `money/split` gives the difference to the last part, so
  the parts always add up to the total.
- **A day that does not exist becomes the last one of the month**: January 31
  plus one month is February 28 or 29.
- **A spreadsheet is never guessed in silence.** `1.234` is a thousand unless its
  column shows otherwise, and `04/05` is the fourth of May unless some date of the
  column only makes sense with the month first. What stays unclear is refused, and
  no amount is rounded.

## Development

It needs Java 25, the [Clojure CLI](https://clojure.org/guides/install_clojure),
[babashka](https://babashka.org) and Docker.

Run `make` to list the targets. `make ci` runs what the pipelines run.

| Pipeline | What it does |
|---|---|
| [Quality](.github/workflows/quality.yml) | format, lint, conventions and no reflection |
| [Tests](.github/workflows/test.yml) | every test, with a real PostgreSQL |
| [Documentation](.github/workflows/docs.yml) | links |
| [Security](.github/workflows/security.yml) | secrets in the history and known vulnerabilities |

They are written once, in [`fintrack`](https://github.com/AF2B/fintrack/tree/main/.github/workflows).

## Versions

Tags are `v1`, `v2`, `v3`... The [changelog](CHANGELOG.md) says what each one
brought. A service takes a version in its `deps.edn`:

```clojure
io.github.af2b/fintrack-domain
{:git/url "https://github.com/AF2B/fintrack-domain"
 :git/tag "v13"
 :git/sha "the commit of the tag"}
```

Versions `v2` to `v8` were written in Go, and `v9` to `v12` in Haskell. The one
before them was written in OCaml and lives on
[GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-domain).
