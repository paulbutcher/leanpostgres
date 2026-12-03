# Changelog

## [0.10.0] - 2026-12-03

- Fix: reading a cell outside the result raises an error instead of crashing.
- Fix: text containing U+0000 raises SQLSTATE `22021` instead of reaching Postgres truncated.
- Fix: a lost connection raises SQLSTATE `08006` with libpq's message, where it had neither.
- Fix: the client encoding is always UTF-8, overriding the connection string and the database's encoding.

## [0.9.0] - 2026-11-24

Breaking: requires Lean 4.36.0; update to lean-json 0.4.0.

## [0.8.1] - 2026-10-19

Chore: bump dependencies.

## [0.8.0] - 2026-10-08

Report the violated constraint on `Error`.

## [0.7.3] - 2026-09-08

Update to lean-json 0.3.0.

## [0.7.2] - 2026-08-29

Update to lean-json 0.2.0 and Lean 4.33.1.

## [0.7.1] - 2026-08-24

Binding a parameter no longer relies on a partial function.

## [0.7.0] - 2026-08-22

Get rid of a few partial functions

## [0.6.1] - 2026-08-20

`Row`, `ResultColumn`, and `QueryParam` can be derived from a `module`.

## [0.6.0] - 2026-08-20

Switch to lean-json instead of Lean.Data.Json.

## [0.5.0] - 2026-08-17

- Pools replace connections the database has closed
- Connections are opened as callers need them rather than all at once
- `Pool.withBorrowed` reports whether a session still needs setting up
- `PoolOptions`, `Pool.statistics`, and `Conn.isLive`
- `transaction` no longer discards an error's SQLSTATE when its rollback fails

## [0.4.0] - 2026-08-15

- Move tests into separate package
- Column counts

## [0.3.0] - 2026-08-10

Connection pool

## [0.2.0] - 2026-08-04

Multi-statement SQL scripts

## [0.1.0] - 2026-07-30

Initial release.
