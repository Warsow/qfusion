# Performance Profiling and Tracing

The Rust engine uses two complementary layers:

- **`profiling` scopes** cover the 125 Hz engine, frame loop, loaders, and renderer. They compile to no-ops without a profiling backend, so normal builds preserve the existing hot-path cost and simulation behavior.
- **`tracing` events and spans** provide structured client/content diagnostics. `qf-client` installs an `EnvFilter`-controlled console layer and can attach a Chrome trace writer.

The `profile` feature is opt-in. It enables the `profiling` crate's tracing backend, including spans emitted internally by `wgpu-core` and `wgpu-hal`, and adds `tracing-chrome`.

## Capture a Chrome / Perfetto Trace

From the repository root:

```sh
cargo run -p qf-client --release --features profile -- \
  "<basewsw>/map_wbomb1.pk3" \
  --trace trace.json
```

For repeatable bounded captures, exit after a number of redraw frames:

```sh
cargo run -p qf-client --release --features profile -- \
  "<basewsw>/map_wbomb1.pk3" \
  --trace trace.json --trace-frames 1000
```

`QF_TRACE=trace.json` is equivalent to `--trace trace.json`. Passing either option without `--features profile` is an error. `--trace-frames` requires a trace destination.

Open the generated JSON at [ui.perfetto.dev](https://ui.perfetto.dev/) and inspect:

- client frame, presentation, simulation catch-up, audio update (`client::audio_update`), explosion audio (`client::audio_explosions`), and HUD work;
- fixed-tick simulation and five always-on `MapTick` phase scopes (`qf-sim::schedule::movement`, `qf-sim::schedule::weapons`, `qf-sim::schedule::touch`, `qf-sim::schedule::movers`, `qf-sim::schedule::finish`), plus conditional `.run_if` sub-scopes for noclip/walking, weapon knockback/projectiles, pickups/thinks/timers, mover pose sync, and Bomb objective model sync;
- Rhai hook calls;
- BSP/content loading and renderer resource preparation;
- renderer effects through `FxRenderer` (`render::fx_*`) and `wgpu-core` / `wgpu-hal` CPU work;
- GPU `BSP world` and `HUD` pass durations when the adapter supports `TIMESTAMP_QUERY`.


## Chrome Trace Filtering

Chrome/Perfetto traces use a separate `EnvFilter`, not `RUST_LOG`. The default filter retains all qfusion CPU profiling scopes, GPU timestamp events, audio stats, and top-level `wgpu-core` command/present and `wgpu-hal` spans while suppressing high-volume per-handle, transfer, initialization, and `winit` noise. This keeps routine traces concise without losing the main CPU/GPU frame timeline. `tracy.frame_mark` events remain in Chrome traces but are never printed by the console formatter.

Override the trace filter directly with `QF_TRACE_FILTER`:

```sh
QF_TRACE_FILTER='info,qf_client=debug,wgpu_core=warn' cargo run -p qf-client \
  --release --features profile -- <map> --trace trace.json
```

For detailed `wgpu-core` internals, enable the full-wgpu preset with `QF_TRACE_WGPU=1` (an explicit `QF_TRACE_FILTER` takes precedence):

```sh
QF_TRACE_WGPU=1 cargo run -p qf-client --release --features profile -- \
  <map> --trace wgpu-trace.json
```

The opt-in preset records `wgpu_core=info` and `wgpu_hal=info`; omit `QF_TRACE_WGPU` or set it to `0` or an empty value for the concise default.

## Collision-Heavy Traces

High-frequency collision entry scopes are disabled during ordinary profiling to avoid distorting tight movement loops. Enable them explicitly:

```sh
cargo run -p qf-client --release --features profile-collision -- \
  "<basewsw>/map_wbomb1.pk3" \
  --trace collision.json --trace-frames 500
```

`profile-collision` includes `profile` and instruments entry points such as `Bsp::trace`, `Bsp::position_test`, and `Bsp::trace_model`. Inner brush, patch, and plane loops remain uninstrumented.

## Console Filtering

The default console filter is:

```text
info,wgpu_core=warn,wgpu_hal=warn,naga=warn
```

Override it with `RUST_LOG`:

```sh
# CPU, loader, and qf-client diagnostics
RUST_LOG=debug cargo run -p qf-client --features profile -- <map>

# Resolved GPU pass measurements
RUST_LOG=info,qf_client::gpu=debug cargo run -p qf-client --features profile -- \
  <map> --trace trace.json

# Audio callback/control-side runtime counters
RUST_LOG=info,qf_client::audio=debug cargo run -p qf-client -- <map>
```

`QF_SHADER_WARNINGS=1` and `QF_DEBUG_SHADERS=1` continue to enable their legacy shader diagnostics through the console filter. `--help`, CLI usage errors, and final user-facing output remain direct standard output.

## GPU Timing

With `profile`, the adapter's features are checked before requesting `TIMESTAMP_QUERY`. If unsupported, GPU timing is disabled with one informational diagnostic. Supported adapters use a three-slot query/readback ring; completed samples are polled without blocking normal redraws and reported as rolling average and peak milliseconds for the world and HUD passes.

## Repeatable MapTick Benchmark and Fingerprint Harness

The release-only performance/fingerprint test is repeatable and is intentionally ignored by normal test runs:

```sh
cargo test -p qf-game --release --test perf_and_fingerprint -- --ignored --nocapture --test-threads=1
```

Run it without additional parallel test workers. It exercises repeatable fixed-tick workloads and prints the canonical state/fingerprint data for comparison with the checked-in performance and determinism expectations.

## Real-Time Audio Rule

The `cpal` mixer callback is not instrumented with `profiling` or `tracing`. It records relaxed-atomic counters for active voices, dropped voices/commands, callback count, and peak callback duration. `qf-client` reads that snapshot on the control thread. This preserves the mixer's allocation-free, lock-free callback invariant.

## Determinism Rule

Tracing and profiling must not add wall-clock values, change iteration order, consult clocks from Rhai, or alter seeded RNG use. `qf-sim` replay/state-hash and `qf-game` determinism tests are part of validation for profiling-enabled builds.
