# Changelog

What each version brought. The newest one comes first.

## v9 (2026-12-31)

- The vocabulary is written in Haskell, with the same rules and the same formats of file
- A second package, `fintrack-service`, holds what every service repeated: settings, HTTP, PostgreSQL, migrations, logs, metrics and calls between services
- A spreadsheet can also be written, and the columns of a file are found by name in one place
- Four pipelines check the format, the tests, the documentation and the security

## v8 (2026-12-26)

- Fix how amounts, dates, OFX, CSV, HTML and Excel files are read

## v7 (2026-12-25)

- Amounts of more OFX statements are read

## v6 (2026-12-25)

- Read OFX statements and .ods files

## v5 (2026-12-25)

- Read OFX statements and .ods files

## v4 (2026-12-25)

- Read spreadsheets of any common format

## v3 (2026-12-25)

- Offer 22 built-in categories, with salary and extra income

## v2 (2026-12-25)

- Amounts in cents, with an exact split
- Days and months without a time zone
- Built-in and custom categories
- Income and expense

## v1 (2026-09-27)

- The implementation in OCaml, which lives on GitLab
