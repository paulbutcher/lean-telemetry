/-
Copyright (c) 2026 Paul Butcher. All rights reserved.
Released under Apache 2.0 license as described in the file LICENSE.
-/
module

public import Telemetry.Sdk.Data

public section

namespace Telemetry.Sdk

/--
Arrays rather than single values, even though nothing batches yet and each call carries exactly
one element, so that batching can arrive without breaking exporters. An export may throw: `install`
reports the failure on stderr and drops the data.
-/
structure Exporter where
  exportSpans : Array SpanData → IO Unit
  exportLogs : Array LogRecord → IO Unit
  shutdown : IO Unit := pure ()

end Telemetry.Sdk
