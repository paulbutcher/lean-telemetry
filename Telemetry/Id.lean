/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Telemetry.Context

public section

namespace Telemetry

def hexDigit (n : UInt8) : Char :=
  if n < 10 then
    Char.ofNat ('0'.toNat + n.toNat)
  else
    Char.ofNat ('a'.toNat + n.toNat - 10)

def hexOfBytes (bytes : ByteArray) : String :=
  bytes.foldl (init := "") fun acc b =>
    (acc.push (hexDigit (b >>> 4))).push (hexDigit (b &&& 0xf))

/--
W3C Trace Context and OTLP treat an all-zero id as invalid, so it is replaced with a fixed one.
That makes one id twice as likely as any other, which nothing can observe; forcing a bit on
instead would take randomness from every id.
-/
@[expose] def nonzero (bytes : ByteArray) : ByteArray :=
  if bytes.data.any (· != 0) then bytes else ⟨(Array.replicate (bytes.size - 1) 0).push 1⟩

def freshTraceId : IO String := (hexOfBytes ∘ nonzero) <$> IO.getRandomBytes 16

def freshSpanId : IO String := (hexOfBytes ∘ nonzero) <$> IO.getRandomBytes 8

def SpanContext.root : IO SpanContext :=
  return { traceId := ← freshTraceId, spanId := ← freshSpanId }

/-- A child shares its parent's trace, so only the span id is fresh. -/
def SpanContext.child (parent : SpanContext) : IO SpanContext :=
  return { parent with spanId := ← freshSpanId }

end Telemetry
