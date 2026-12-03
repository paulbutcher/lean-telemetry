# Changelog

## [0.6.0] - 2026-12-03

- A failing exporter no longer throws into instrumented code, duplicates a span, or starves the exporters after it, at export or at shutdown
- `span` and `spanning` require `MonadFinally`, and report a span ended by a non-`IO.Error` throw such as `ExceptT`'s
- `Hooks` closures run in `BaseIO`
- Every detected resource carries the `telemetry.sdk.*` attributes, and a `service.name` that defaults to `unknown_service:<executable>`
- `libraryName` and `libraryVersion` move from `Telemetry.Sdk.Otlp` to `Telemetry.Sdk`
- `host.name` comes from the operating system rather than `HOSTNAME`, and is left out rather than reported as `unknown`
- `Value.int` holds an `Int64`, and an integer outside that range becomes text rather than invalidating the OTLP request
- Generated trace and span ids are never all zeros

## [0.5.2] - 2026-10-20

- Bump dependencies

## [0.5.1] - 2026-09-01

- `db.collection.name` in `Telemetry.Conventions`

## [0.5.0] - 2026-08-29

- A flat row carrying only one of the two context ids is refused rather than read as an empty id
- Various tidyups.

## [0.4.0] - 2026-08-21

- `flat_json` support
- `Telemetry.Parse`, which reads that format back into spans and log records

## [0.3.0] - 2026-08-20

Switched to Lean's module system

## [0.2.0] - 2026-08-17

- Test helpers
- OLTP over HTTP

## [0.1.0] - 2026-08-14

Initial release.
