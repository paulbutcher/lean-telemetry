/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Telemetry.Sdk.Config
import Telemetry.Sdk.Console
public import Telemetry.Sdk.Resource

public section

namespace Telemetry.Sdk

structure Installation where
  resource : Resource
  exporters : Array Exporter

initialize installation : IO.Ref (Option Installation) ← IO.mkRef none

/-- Every exporter sees every span and every log record; this is how one process can serve both
a human watching a terminal and a collector. Each exporter's failures are contained separately, so
one that fails keeps nothing from the others. -/
def install (resource : Resource) (exporters : Array Exporter) : IO Unit := do
  installation.set (some { resource, exporters })
  let guarded ← exporters.mapM fun exporter => return (exporter, ← Failures.new)
  installHooks {
    reportSpan := fun span startUnixNano endUnixNano => do
      let data ← SpanData.ofSpan span startUnixNano endUnixNano
      guarded.forM fun (exporter, failures) => failures.guard (exporter.exportSpans #[data])
    emitLog := fun record =>
      guarded.forM fun (exporter, failures) => failures.guard (exporter.exportLogs #[record])
  }

/-- Every exporter is shut down, whichever of them fail. -/
def shutdown : IO Unit := do
  clearHooks
  if let some installed ← installation.get then
    for exporter in installed.exporters do
      if let .error e ← exporter.shutdown.toBaseIO then
        Output.announce s!"exporter shutdown failed: {e}"
  installation.set none

/-- Nothing is buffered, so there is nothing to flush; applications should still call it. -/
def flush : IO Unit := pure ()

private def onlySignals (exporter : Exporter) (spans logs : Bool) : Exporter :=
  { exporter with
    exportSpans := if spans then exporter.exportSpans else fun _ => pure ()
    exportLogs := if logs then exporter.exportLogs else fun _ => pure () }

private def build (resource : Resource) (config : Config) (kind : ExporterKind) : IO Exporter :=
  match kind with
  | .console =>
    match config.consoleFormat with
    | .pretty => pure Console.pretty
    | .otlpJson => pure (Console.otlpJson resource)
    | .flatJson => pure (Console.flatJson resource)
  | .file => File.otlpJson resource config.file
  | .otlp => Http.otlpJson resource config.otlp

/-- `extraAttrs` contributes resource attributes the environment cannot supply, and is overridden
by `OTEL_RESOURCE_ATTRIBUTES` and `OTEL_SERVICE_NAME`. -/
def installFromEnv (extraAttrs : Attrs := []) : IO Unit := do
  let (config, warnings) ← Config.fromEnv
  for warning in warnings do
    Output.stderr s!"lean-telemetry: {warning}\n"
  if config.disabled then
    return
  let resource ← Resource.detect extraAttrs
  -- One exporter per kind even when both signals want it, so that both share its stream.
  let kinds := (config.traces ++ config.logs).eraseDups
  let exporters ← kinds.toArray.mapM fun kind => do
    let exporter ← build resource config kind
    return onlySignals exporter (config.traces.contains kind) (config.logs.contains kind)
  if exporters.isEmpty then
    return
  install resource exporters

end Telemetry.Sdk
