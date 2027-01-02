# Changelog

What each version brought. The newest one comes first.

## v17 (2027-01-02)

- `migrate` tells its result in one line: before, it also wrote every setting of the database connection

## v16 (2027-01-02)

- A program puts its own configuration over the one of a service, such as a site in front of it

## v15 (2027-01-01)

- `fields/part` reads the part of an answer that matters, and ignores what another service starts to tell
- `result/at-once` runs steps at the same time and stops at the first failure

## v14 (2027-01-01)

- `identifier/named` makes an identifier from a name, the same one in every program
- A list of files and a list of counts are stored as the other lists
- A list that starts with false is stored as it is: before, it became empty values
- A column whose name ends in a number keeps its name, such as `quantity_e4`
- `http/recorded` answers what was created and has nothing to tell

## v13 (2027-01-01)

- The vocabulary and the ground of the services are written in Clojure, over the Borba framework, with the same rules, formats of file and answers
- A service is a configuration: routes, components and settings are data, and every setting that is wrong is told at once
- A broken Excel file of 1997 to 2003 never stops the program: a number of a text above the limit of an integer did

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
