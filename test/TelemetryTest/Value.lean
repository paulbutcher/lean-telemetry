/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

import Telemetry.Value
meta import Telemetry.Value

/-!
These check that the coercions make call sites elaborate without ceremony, which is the whole
point of them, and that each one lands on the constructor it claims.
-/

namespace TelemetryTest.Value

open Telemetry

example : Attrs :=
  [("db.system.name", "postgresql"),
   ("http.response.status_code", 200),
   ("http.request.resend_count", (3 : Nat)),
   ("error", true),
   ("sampling.ratio", 0.25),
   ("http.request.header.accept", .arr ["text/html", "text/plain"])]

#guard (("k", 200) : String × Value).2 == Value.int 200
#guard ((0.5 : Value)) == Value.float 0.5
#guard (("k", (-7 : Int)) : String × Value).2 == Value.int (-7)

/-- A value that is an `.int` is the integer it was made from: out of range, `ofInt` gives up the
type rather than the number. -/
theorem ofInt_exact (v : Int) (x : Int64) (h : Value.ofInt v = .int x) : x.toInt = v := by
  unfold Value.ofInt at h
  split at h
  · cases h
    rename_i hr
    exact Int64.toInt_ofInt_of_le hr.1 hr.2
  · cases h

theorem ofInt_inRange (v : Int) (lo : -2 ^ 63 ≤ v) (hi : v < 2 ^ 63) :
    Value.ofInt v = .int (Int64.ofInt v) := by
  simp only [Value.ofInt, lo, hi, and_self, ↓reduceIte]

#guard Value.ofInt (2 ^ 63) == .str "9223372036854775808"
#guard Value.ofInt (-2 ^ 63) == .int (-9223372036854775808)

end TelemetryTest.Value
