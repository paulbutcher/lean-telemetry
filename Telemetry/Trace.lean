/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Telemetry.Clock
public import Telemetry.Hooks
public import Telemetry.Id
public import Telemetry.Monad

public section

namespace Telemetry

private def openSpan (parent : Option SpanContext) (name : String) (kind : SpanKind)
    (attrs : Attrs) : IO ActiveSpan := do
  let ctx ← match parent with
    | some parent => parent.child
    | none => SpanContext.root
  return {
    ctx
    parentSpanId := parent.map (·.spanId)
    kind
    name := ← IO.mkRef name
    attrs := ← IO.mkRef attrs
    status := ← IO.mkRef (.unset, none)
  }

/--
Runs `act` under a new child of the current span, reporting the span however `act` ends: a
failed operation is the one most worth finding afterwards. A failure is re-raised unchanged after
the span is given status `error`; only an `IO.Error` has a message to record, so any other
failure, such as an `ExceptT` throw, leaves the status message as `act` set it.
-/
def span [Monad m] [MonadLiftT IO m] [MonadExceptOf IO.Error m] [MonadFinally m]
    [MonadTelemetry m] (name : String) (act : Span → m α)
    (kind : SpanKind := .internal) (attrs : Attrs := []) : m α := do
  match ← currentHooks with
  | none => act .inert
  | some hooks =>
    let parent ← currentSpan
    let active ← openSpan parent name kind attrs
    let startUnixNano ← Clock.wallNanos
    let startMono ← Clock.monoNanos
    let run := tryCatchThe IO.Error (withSpanContext (some active.ctx) (act (.active active)))
      fun e => do
        Span.setStatus (.active active) .error (some (toString e))
        throwThe IO.Error e
    let report (result : Option α) : IO Unit := do
      if result.isNone then
        active.status.modify fun (code, message) => (.error, if code == .error then message else none)
      let elapsed := (← Clock.monoNanos) - startMono
      hooks.reportSpan active startUnixNano (startUnixNano + elapsed)
    let (result, ()) ← tryFinally' run fun result => report result
    return result

/-- `span` for actions with no interest in the span they are running under. -/
def spanning [Monad m] [MonadLiftT IO m] [MonadExceptOf IO.Error m] [MonadFinally m]
    [MonadTelemetry m] (name : String) (act : m α)
    (kind : SpanKind := .internal) (attrs : Attrs := []) : m α :=
  span name (fun _ => act) kind attrs

end Telemetry
