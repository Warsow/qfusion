# Performance Profiling and Tracing

## Instrumentation

`qf-client` and `qf-server` use opt-in `profiling` scopes and structured `tracing`. Their `profile` features enable the tracing profiling backend and Chrome trace output. `qf-client` additionally offers `profile-collision` for collision-entry scopes. Instrumentation is presentation/observability only; it must not affect simulation iteration order, hashes, RNG or server authority.

The audio device callback remains a real-time boundary: diagnostics are read from counters on the control thread, not by adding tracing work to the callback.

## Client Chrome/Perfetto trace

From the worktree root, with the target directory isolated and the map/content installed:

```powershell
$env:CARGO_TARGET_DIR = 'C:\path\to\isolated-target'
cargo run --locked -p qf-client --release --features profile -- '<basewsw>\map_wbomb1.pk3' --trace client.json --trace-frames 1000
```

`--trace-frames` bounds a run and requires a trace destination. `QF_TRACE=<file>` is the environment equivalent of `--trace`; tracing flags require `--features profile`. Open the resulting JSON in [Perfetto](https://ui.perfetto.dev/). Client trace scopes cover redraw, networking/session stepping, HUD/audio and renderer work; GPU timestamps are adapter-feature-gated.

For collision-heavy captures, use the client feature that also enables collision instrumentation:

```powershell
cargo run --locked -p qf-client --release --features profile-collision -- '<basewsw>\map_wbomb1.pk3' --trace collision.json --trace-frames 500
```

`RUST_LOG` filters console diagnostics. `QF_TRACE_FILTER` filters Chrome trace spans; `QF_TRACE_WGPU=1` enables the detailed wgpu trace preset. The server and client have distinct subscribers/traces; do not combine them into one trace unless an external collector is deliberately configured.

## Dedicated server trace

The actual server CLI accepts `--trace FILE` and `--trace-ticks N`; the latter requires a trace and bounds a deterministic tick-limited run:

```powershell
cargo run --locked -p qf-server --release --features profile -- '<basewsw>\map_wbomb1.pk3' --game-dir '<basewsw>' --pure --trace server.json --trace-ticks 1000
```

Server simulation is fixed at 125 Hz. Snapshot cadence is configurable via `--snapshot-hz`; it is not the simulation step rate.

## Repeatable measurements and tests

The current standalone opt-in measurement harnesses are in `qf-protocol/tests/codec_bench.rs` and `qf-server/tests/net_perf.rs`. They are ignored tests and must be run serially against an isolated target directory. In PowerShell:

```powershell
$env:CARGO_TARGET_DIR = 'C:\path\to\isolated-target'
$env:QF_CODEC_PERF_JSON = '1'
cargo test --locked -p qf-protocol --release --test codec_bench -- --ignored --nocapture --test-threads=1
$env:QF_NET_PERF_JSON = '1'
cargo test --locked -p qf-server --release --test net_perf -- --ignored --nocapture --test-threads=1
```

These report measurements; they do not prove a general performance guarantee. Any codec/server thresholds in the project plan are budgets to compare against observed samples, not measured results asserted by this document. The general focused validation set is:

```powershell
cargo test --locked -p qf-protocol
cargo test --locked -p qf-server --test virtual_net --test live_udp --test http_content --test gametype_host --test gametype_sandbox --test bot_seam
cargo test --locked -p qf-client
```

Run Cargo commands one at a time when they share `CARGO_TARGET_DIR`. No current gametype-host fingerprint benchmark is described here; profiling must use the existing server/protocol harnesses rather than a deleted host target.