# fintrack-domain

The vocabulary shared by the services of the FinTrack platform, in Go. Every
package is pure: no I/O, no clock, no global state.

| Package | What it holds |
|---|---|
| `money` | amounts in cents, exact split, proportions in basis points |
| `calendar` | days and months without a time zone |
| `category` | 22 built-in categories, and the custom ones |
| `flow` | money that comes in or goes out |

## Architecture

No package here imports another one, and the services import only what they use.

```mermaid
flowchart LR
  every["ledger, goals,<br/>reporting, gateway"] --> money & calendar & category
  most["ledger, reporting,<br/>gateway"] --> flow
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

## Development

Run `make` to list the targets. `make ci` is what the pipeline runs, and
`make fuzz` looks for counterexamples of the rules above.

## Versions

Tags are `v1`, `v2`, `v3`... Go modules only resolve semantic versions, so a
service requires the commit of the tag:

```bash
go get github.com/AF2B/fintrack-domain@$(git ls-remote https://github.com/AF2B/fintrack-domain.git 'refs/tags/v2^{}' | cut -f1)
```

The implementation before `v2` was written in OCaml and lives on
[GitLab](https://gitlab.com/andre.borbaaf2b/fintrack-domain).
