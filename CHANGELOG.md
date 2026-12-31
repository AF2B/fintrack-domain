# Changelog

What each version brought. The newest one comes first.

## v12 (2026-12-31)

- A restart of the database is not noticed by who uses the application: before, the first requests after it failed
- A program that cannot start tells the reason in one line, such as the setting that is missing

## v11 (2026-12-31)

- A file above the limit is always answered with its reason: before, the connection could break and the person saw a network error

## v10 (2026-12-31)

- A program can answer some requests by itself and send the others somewhere else, with the same identifier, log and metrics
- A service may read any answer of another one, and a connection that breaks in the middle is told as a service that does not answer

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
