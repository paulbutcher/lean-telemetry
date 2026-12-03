/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

import Leancurl
import Telemetry.Failures
public import Telemetry.Sdk.Exporter
public import Telemetry.Sdk.Otlp

/-!
OTLP/JSON over HTTP, for handing off to a collector in the same execution environment where that
collector cannot read files. The traffic is not expected to leave the machine, which is what
allows TLS, authentication, retry and queueing to be left out: once the collector has the data it
owns delivery, and everything before that is a loopback socket.
-/

public section

namespace Telemetry.Sdk.Http

def defaultEndpoint : String := "http://localhost:4318"

def defaultTimeoutMillis : Nat := 10000

def tracesPath : String := "/v1/traces"

def logsPath : String := "/v1/logs"

structure Config where
  traces : String
  logs : String
  timeoutMillis : Nat
  deriving Repr, BEq

/-- Appends a signal's path to a base endpoint, whether or not the base ends in a separator. -/
@[expose] def signalUrl (base path : String) : String :=
  (base.dropEndWhile (· == '/')).toString ++ path

/--
A base endpoint carries the signal's path; a per-signal endpoint is a complete URL and is used
exactly as given.
-/
@[expose] def resolve (base traces logs : Option String) (timeoutMillis : Nat) : Config :=
  let root := base.getD defaultEndpoint
  { traces := traces.getD (signalUrl root tracesPath)
    logs := logs.getD (signalUrl root logsPath)
    timeoutMillis }

def default : Config := resolve none none none defaultTimeoutMillis

/--
Failures are recorded here rather than raised, so that each can say which endpoint it was trying
to reach and what the collector answered.
-/
private def post (config : Config) (failures : Failures) (url body : String) : IO Unit := do
  let request : Leancurl.Request := {
    url
    method := .post
    headers := [("Content-Type", "application/json")]
    body := some body.toUTF8
    timeoutMs := some config.timeoutMillis.toUInt32
    followRedirects := false
  }
  match ← (Leancurl.Curl.send request).toBaseIO with
  | .error e => failures.record s!"{url}: {e}"
  | .ok (.error e) => failures.record s!"{url}: {e.message}"
  | .ok (.ok response) =>
    if 200 ≤ response.status && response.status < 300 then
      failures.recover "collector reachable again"
    else
      failures.record s!"{url}: collector answered {response.status}"

/--
Nothing is opened here, so a collector that is not yet listening does not stop an application
starting. Each export is its own connection: an execution environment that freezes between
invocations freezes both ends of a kept one, and it would be resumed against a peer that may
long since have dropped it.
-/
def otlpJson (resource : Resource) (config : Config) : IO Exporter := do
  let failures ← Failures.new
  return {
    exportSpans := fun spans => post config failures config.traces (Otlp.traceRequest resource spans)
    exportLogs := fun records => post config failures config.logs (Otlp.logsRequest resource records)
  }

end Telemetry.Sdk.Http
