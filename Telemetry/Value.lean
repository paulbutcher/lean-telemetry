/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public section

namespace Telemetry

/--
The values an attribute may take, mirroring OTLP's `AnyValue`. There is no decimal case:
OTLP has none, so durations travel as start and end timestamps rather than as a
pre-computed attribute.
-/
inductive Value where
  | str (v : String)
  | int (v : Int64)
  | bool (v : Bool)
  | float (v : Float)
  | arr (vs : List Value)
  deriving Repr, BEq, Inhabited

abbrev Attrs := List (String × Value)

instance : Coe String Value := ⟨.str⟩
/--
The one way from an unbounded integer to a `Value`. OTLP carries integers as int64, and a value
out of that range would make the collector refuse the whole request, so such a value becomes its
decimal text instead: never clamped or wrapped, because a wrong number is worse than a string.
-/
@[expose] def Value.ofInt (v : Int) : Value :=
  if -2 ^ 63 ≤ v ∧ v < 2 ^ 63 then .int (Int64.ofInt v) else .str (toString v)

instance : Coe Int Value := ⟨Value.ofInt⟩
instance : Coe Nat Value := ⟨fun n => Value.ofInt n⟩
instance : Coe Bool Value := ⟨.bool⟩
instance : Coe Float Value := ⟨.float⟩
instance : Coe (List Value) Value := ⟨.arr⟩

instance : OfNat Value n := ⟨Value.ofInt n⟩
instance : OfScientific Value := ⟨fun m e d => .float (OfScientific.ofScientific m e d)⟩

end Telemetry
