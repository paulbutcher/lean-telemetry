/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Telemetry
import Std.Async.System

public section

namespace Telemetry.Sdk

def libraryName : String := "lean-telemetry"

def libraryVersion : String := "0.5.2"

structure Resource where
  attrs : Attrs
  deriving Repr, BEq, Inhabited

namespace Resource

/-- Attributes from `upper` win, since they come from a more explicit source. -/
@[expose] def merge (lower upper : Attrs) : Attrs :=
  lower.filter (fun (key, _) => !upper.any fun (other, _) => other == key) ++ upper

/-- Parses `OTEL_RESOURCE_ATTRIBUTES`: comma-separated `key=value` pairs. -/
def parseAttributes (spec : String) : Attrs :=
  spec.splitOn "," |>.filterMap fun pair =>
    match pair.splitOn "=" with
    | [] => none
    | [_] => none
    | key :: value =>
      let key := key.trimAscii.toString
      if key.isEmpty then none
      else some (key, .str (String.intercalate "=" value |>.trimAscii.toString))

/-- The specification's default, which falls back to `unknown_service` alone when the executable
cannot be named. -/
private def defaultServiceName : BaseIO String := do
  match (← IO.appPath.toBaseIO).toOption.bind (·.fileName) with
  | some executable => return s!"unknown_service:{executable}"
  | none => return "unknown_service"

/--
Includes the attributes the specification requires of every resource. Each is a default, which
anything the application or the deployment supplies outranks.

The host is named by the operating system, not by `HOSTNAME`, which shells often do not export. A
host that cannot be named is left out rather than given a placeholder, which would group unrelated
machines together.
-/
def detected : IO Attrs := do
  let host := (← Std.Async.System.getHostName.toBaseIO).toOption.filter (!·.isEmpty)
  return [
    (Conventions.serviceName, .str (← defaultServiceName)),
    (Conventions.telemetrySdkName, .str libraryName),
    (Conventions.telemetrySdkLanguage, .str "lean"),
    (Conventions.telemetrySdkVersion, .str libraryVersion),
    (Conventions.processPid, Value.ofInt (← IO.Process.getPID).toNat)]
    ++ (host.map fun name => (Conventions.hostName, .str name)).toList

/--
In increasing order of precedence: what could be detected, then `extra`, then
`OTEL_RESOURCE_ATTRIBUTES`, then `OTEL_SERVICE_NAME`.

`extra` sits below the environment so that an application can supply what the environment cannot
know, such as an identifier for an execution environment it is running in, without taking the
deployment's ability to override it.
-/
def assemble (detected : Attrs) (attributes serviceName : Option String)
    (extra : Attrs := []) : Resource :=
  let fromEnv := (attributes.map parseAttributes).getD []
  let service := (serviceName.map fun name => [(Conventions.serviceName, Value.str name)]).getD []
  { attrs := merge (merge (merge detected extra) fromEnv) service }

def detect (extra : Attrs := []) : IO Resource :=
  return assemble (← detected) (← IO.getEnv "OTEL_RESOURCE_ATTRIBUTES")
    (← IO.getEnv "OTEL_SERVICE_NAME") extra

end Resource

end Telemetry.Sdk
