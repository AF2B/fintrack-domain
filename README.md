# fintrack-domain

The vocabulary shared by the services of the FinTrack platform, in Go. Every
package is pure: no I/O, no clock, no global state.

[![CI](https://github.com/AF2B/fintrack-domain/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/AF2B/fintrack-domain/actions/workflows/ci.yml)
[![Version](https://img.shields.io/github/v/tag/AF2B/fintrack-domain?label=version)](https://github.com/AF2B/fintrack-domain/tags)

- [Architecture](#architecture)
- [Rules](#rules)
- [Development](#development)
- [Versions](#versions)

| Package | What it holds |
|---|---|
| `money` | amounts in cents, exact split, proportions in basis points |
| `calendar` | days and months without a time zone |
| `category` | 22 built-in categories, and the custom ones |
| `flow` | money that comes in or goes out |
| `table` | reads spreadsheets and statements: `.xlsx`, `.xlsm`, `.xls`, `.ods`, `.ofx`, `.csv`, `.tsv`, `.txt` |

## Architecture

Only `table` imports others here, `money` and `calendar`. The services import only
what they use.

```mermaid
flowchart LR
  every["ledger, goals,<br/>reporting, gateway"] --> money & calendar & category
  coupons --> money & calendar
  most["ledger, reporting,<br/>gateway"] --> flow
  files["ledger, goals"] --> table
  table --> money & calendar
```

How `table` finds out what a file is. The name does not count, because banks give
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

How `Split` divides an amount without losing a cent:

```mermaid
flowchart TD
  start(["R$ 100,00 in 3 parts"]) --> enough{{"At least one cent<br/>for each part?"}}
  enough -->|no| refused([ErrInvalidSplit])
  enough -->|yes| down["Every part is rounded down<br/>R$ 33,33"]
  down --> last["The last one is what is left<br/>100,00 - 2 x 33,33 = 33,34"]
  last --> parts(["33,33 + 33,33 + 33,34"])
```

## Rules

- **Money is never a float.** `Split` gives the difference to the last part, so
  the parts always add up to the total.
- **A day that does not exist becomes the last one of the month**: January 31
  plus one month is February 28 or 29.
- **A spreadsheet is never guessed in silence.** `1.234` is a thousand unless its
  column shows otherwise, and `04/05` is the fourth of May unless some date of the
  column only makes sense with the month first. What stays unclear is refused, and
  no amount is rounded.

## Development

Run `make` to list the targets. `make ci` is what the pipeline runs, and
`make fuzz` looks for counterexamples of the rules above.

## Versions

Tags are `v1`, `v2`, `v3`... Go modules only resolve semantic versions, so a
service requires the commit of the tag:

```bash
go get github.com/AF2B/fintrack-domain@$(git ls-remote https://github.com/AF2B/fintrack-domain.git 'refs/tags/v8^{}' | cut -f1)
```

The implementation before `v2` was written in OCaml and lives on
[GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-domain).
