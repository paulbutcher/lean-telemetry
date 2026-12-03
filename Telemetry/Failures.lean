/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Std.Sync.Mutex
public import Telemetry.Output

public section

namespace Telemetry

/--
Telemetry that cannot be delivered is dropped, never raised into the code that produced it. A
destination that fails on every export must cost the application one line of stderr, not one per
export, so a run of failures is reported when it begins and counted after that.
-/
structure Failures where
  private mk ::
  /-- `none` while exports succeed; during a run of failures, how many were dropped. -/
  private dropped : Std.Mutex (Option Nat)
  deriving Nonempty

def Failures.new : BaseIO Failures :=
  return ⟨← Std.Mutex.new none⟩

/-- If stderr cannot be written either, there is nowhere left to say so. -/
private def announce (message : String) : BaseIO Unit :=
  discard <| (Output.stderr s!"lean-telemetry: {message}\n").toBaseIO

def Failures.record (failures : Failures) (reason : String) : BaseIO Unit := do
  let first ← failures.dropped.atomically do
    let dropped ← get
    set (some (dropped.getD 0 + 1))
    return dropped.isNone
  if first then
    announce s!"{reason}; further export failures will be counted rather than reported"

/-- `recovered` describes what came back, for the line that closes a run of failures. -/
def Failures.recover (failures : Failures) (recovered : String) : BaseIO Unit := do
  let dropped ← failures.dropped.atomically do
    let dropped ← get
    set (none : Option Nat)
    return dropped
  if let some dropped := dropped then
    announce s!"{recovered}; {dropped} export(s) were dropped"

def Failures.guard (failures : Failures) (act : IO Unit) : BaseIO Unit := do
  match ← act.toBaseIO with
  | .ok () => failures.recover "exports succeeding again"
  | .error e => failures.record (toString e)

end Telemetry
