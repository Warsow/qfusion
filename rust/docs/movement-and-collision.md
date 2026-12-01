# Movement Physics, Collision, and Parity Harnesses

Warsow's movement feel—strafe-jumping, forward bunnyhopping, air control, ground dashing, walljumping, crouch sliding, and ramp/step response—is a primary compatibility contract of the Rust port. Movement and collision are engineered as pure, deterministic modules verified directly against the original C++ engine (`source/common/facilities/gs_pmove.cpp` and `cm_*.cpp`).

---

## Movement Implementation (`qf-sim::pmove` & `WalkPlayer`)

`rust/qf-sim/src/movement/pmove/mod.rs` ports `Pmove` and `PM_Move` as a pure function:

```rust
pub fn pmove<W: PmoveWorld>(
    world: &W,
    rules: &PmoveRules,
    state: &mut PmoveState,
    command: &PmoveCommand,
) -> PmoveResult
```

`pmove_with_touch` adds a `&mut dyn PmoveTouch` callback invoked immediately after movement to execute trigger touches (`jump_pad`, `teleport`, `hurt`) and refresh delta angles, matching `PMoveTouchTriggers`.

### Physics Constants & Mechanics

- **Timestep & inputs**: Simulation runs at a fixed **125 Hz** (`msec = 8`). `WalkPlayer` (`qf-sim/src/movement/walk.rs`) clamps normalized `[-1, 1]` movement axes to `i8` (`±127`), converts client `ViewAngles` to legacy entity `Angles` quantized to `i16` shorts (`angle_to_short`), and packs `BUTTON_SPECIAL` (`4`), `BUTTON_WALK` (`2`), and `BUTTON_ZOOM` (`16`).
- **Hulls & gravity**:
  - Standing bounds: `(-16, -16, -24)` to `(16, 16, 40)`, view height `30`.
  - Crouched bounds: `(-16, -16, -24)` to `(16, 16, 16)`, view height `12` (100 ms crouch transition; standing up is deferred while overhead solid geometry obstructs the standing hull).
  - Gravity: `850` against base `800` (`GRAVITY_COMPENSATE = 850 / 800`).
- **Ground movement**: Base max speed `320`, walk speed `160`, crouched speed `100`; ground acceleration `12`, ground friction `8` (omitted on `SURF_SLICK` or during active knockback), deceleration `12`.
- **Air movement**: Air acceleration `1`, air deceleration `2`. Forward-bunny (`PMFEAT_FWDBUNNY`) accelerates with factor `1.00001` below max speed and soft-accelerates (`0.1593`) toward a `925` ceiling; strafe-bunny caps wish speed at `30` with acceleration `70`; `PMFEAT_AIRCONTROL` (`150`) rotates horizontal velocity when turning without braking.
- **Jump & double-jump**: Requested when `up_move >= 10` (requires release between jumps unless `PMFEAT_CONTINOUSJUMP` is active). Base jump speed `280 * (850 / 800)`; upward velocity already above `100` emits `PmEvent::DoubleJump` (`12`), otherwise `PmEvent::Jump` (`13`).
- **Dash & walljump**:
  - Grounded `BUTTON_SPECIAL` with no active knockback triggers a dash (`DEFAULT_DASH_SPEED = 450`, upward `174 * 850/800`, 1000 ms timer, `PmEvent::Dash = 9`), inhibiting walljumps for its first 100 ms.
  - Airborne `BUTTON_SPECIAL` tests surrounding wall directions, rejecting `SURF_SKY` and `SURF_NOWALLJUMP` (`0x80000`), applying `330 * 850/800` upward velocity (`PmEvent::WallJump = 10`, 1300 ms cooldown) or a failed bounce (`PmEvent::WallJumpFailed = 11`, 700 ms cooldown).
- **Crouch slide**: Holding crouch on landing/airborne above walk speed enters a 1500 ms slide (+ 500 ms fade, 700 ms cooldown) when `PMFEAT_CROUCHSLIDING` is enabled, suppressing ground friction and scaling slide control by `3.0`.
- **Slide & step collision**: `PM_SlideMove` clips velocity against up to 5 planes (`PM_OVERBOUNCE = 1.01`); `PM_StepSlideMove` compares direct sliding with stepping up/over/down by `STEP_SIZE = 18.0`.
- **Water, ladders, and landing**: Three-point water depth sampling (water friction `1`, water accel `10`), 1-unit forward trace against `SURF_LADDER` (`DEFAULT_LADDERSPEED = 250`), and landing impact checks (`PmEvent::Fall = 15` above `400` vertical delta; fall damage threshold `675`).

Arithmetic intentionally mirrors the C++ `float` operations—including specific `f64` promotions (`SLIDEMOVE_PLANEINTERACT_EPSILON = 0.05`, `0.001` millisecond scaling)—so branch decisions and flag transitions match reference traces.

---

## World, Patch, and Submodel Collision

Rather than adopting a generic rigid-body library whose contact margins would alter Warsow movement, `qf-sim` and `qf-content` implement Qfusion's collision math directly in `rust/qf-content/src/bsp/collision.rs` and `rust/qf-content/src/bsp/patch.rs`:

1. **Brush clipping & BSP traversal (`Bsp::trace`)**:
   - Walks the BSP node/leaf tree against world model `0` using legacy `ClipBoxToBrush` / `RecursiveHullCheck` equations with `DIST_EPSILON = 1.0 / 32.0`.
   - Zero-length traces (`start == end`) run `position_test` across all leaves within 1 unit of the hull so boxes flush against a wall report `start_solid` identically to the legacy position test.
2. **Bezier patch collision (`bsp::patch`)**:
   - Solid `FACETYPE_PATCH` surfaces without `SURF_NONSOLID` subdivide at `COLLISION_SUBDIVISIONS = 16` into convex quad/triangle `PatchCollide` facets tested alongside leaf brushes.
3. **Inline submodels & movers (`Bsp::trace_model`, `box_touches_model`, `MoverWorld`)**:
   - `Bsp::trace_model` ports `CM_TransformedBoxTrace` for inline models `*1..*N` at an arbitrary `ModelPose` (translation + rotation), transforming sweep endpoints into model space, clipping both brushes and solid patch facets of the submodel, and rotating hit normals back to world space.
   - `Bsp::box_touches_model` executes a zero-length overlap check used by trigger volumes (`trigger_*`).
   - `MoverWorld` combines `BspWorld` (model `0`) with all live ECS `MoverPose`s so moving doors, platforms, buttons, and rotating brushes participate seamlessly in `pmove`, weapon traces, and script line-of-sight checks.
4. **Other players (`PlayerWorld`)**:
   - Living, non-noclip players use the legacy `CM_OctagonModelForBBox` hull and participate in `MASK_PLAYERSOLID` / `CONTENTS_BODY` traces. The wrapper preserves start-solid merging and excludes other-player hits from mover-touch handling.

---

## Parity Verification Harnesses

Movement and collision tests are split into isolated layers so a BSP/collision discrepancy is never confused with a `pmove` integration bug.

### Layer 1: Procedural Multi-Rate Reference Harness (`pmove_trace`)

`source/common/tools/pmove_trace.cpp` compiles the original C++ `Pmove` and `gs_slidebox.cpp` directly (no Qt, SDL, OpenAL, or game packs needed) over procedural planes, slopes, steps, stairs, water, ladders, and overhead crouch obstructions across 16 scenarios and 6 command rates (`125`, `100`, `62.5`, `60`, `50`, and `30` Hz).

Build and run `pmove_trace` from the repository root:

```sh
cmake -S source -B build-pmove -DGAME_MODULES_ONLY=ON -DSERVER_ONLY=ON -DQFUSION_GAME=Warsow
cmake --build build-pmove --target pmove_trace --config Release
```

- On Windows, CMake writes `source\build\Release\pmove_trace_x64.exe`.
- On Linux, CMake writes `source/build/pmove_trace.<arch>` (for example `pmove_trace.x86_64`).

`rust/qf-sim/tests/pmove_traces.rs` replays the checked-in fixtures (`tests/fixtures/pmove_traces.csv` and `pmove_125hz.csv`) against `qf_sim::qf-sim::pmove::pmove` and enforces:

- **Exact invariants**: step count, command `msec`, grounded state, water level, ladder flag, all `PMF_*` movement flags, emitted `(PmEvent, parameter)` sequences, touched entity lists, and zero vs. non-zero step height.
- **Trajectory tolerance**: `0.05` units / units-per-second per component on origin, velocity, view height, and non-zero step height (observed max error across all 96 scenario-rate pairs: `0.0068` position units, `0.0326` u/s velocity).

### Layer 2: Real-BSP Recording & Comparison (`qf-movecmp` & `pmove_replay`)

In `qf-client --freeplay`, pressing **`F9`** (or passing `--record run.qfrec`) records every 125 Hz walking tick into a lossless round-trip text file (`qfusion-movement-recording 1`, implemented in `qf-sim/src/recording/mod.rs`).

```text
qfusion-movement-recording 1
map_name / map_entry / map_size / map_fnv1a64 (hex)
tick_rate_hz / touch_hook / generator
start_origin / start_velocity / start_view_angles / start_view_height / start_mins /
start_maxs / start_flags / start_pm_time / start_gravity / start_delta_angles / stat_<name> x14
ticks N
tick_columns tick,msec,buttons,forward,side,up,angle0,angle1,angle2,x,y,z,vx,vy,vz,grounded,flags,pm_time,view_height,maxs_z,delta0,delta1,delta2,water_level,ladder,step,trigger,events,touches
<N CSV rows>
```

Floats use Rust's shortest round-trip representation, `events` encodes `id:param;...` with legacy numeric IDs (`9..=15`), `touches` encodes `;`-separated entity numbers, and `trigger = 1` marks ticks where map triggers (`jump_pad`, `teleport`) altered player state so movement-only replays resync at those ticks. Every recording embeds the map's byte length and 64-bit FNV-1a hash so `qf-movecmp` refuses mismatched BSPs.

To compare a `.qfrec` recording against the C++ engine on the real BSP collision model, build `pmove_replay` (which links `gs_pmove.cpp` together with `cm_main.cpp`, `cm_q3bsp.cpp`, and `cm_trace*.cpp`):

```sh
cmake -S source -B build-pmove -DGAME_MODULES_ONLY=ON -DSERVER_ONLY=ON -DQFUSION_GAME=Warsow
cmake --build build-pmove --target pmove_replay --config Release
```

Then run `qf-movecmp` (`rust/qf-sim/src/bin/qf-movecmp.rs`):

```sh
# Determinism self-check in Rust only
cargo run -p qf-sim --release --bin qf-movecmp -- compare \
  --recording my-run.qfrec --rust-only

# Full comparison against the C++ collision + pmove binary
cargo run -p qf-sim --release --bin qf-movecmp -- compare \
  --recording my-run.qfrec \
  --legacy-exe source/build/Release/pmove_replay_x64.exe \
  --out-dir cmp-report \
  --per-step
```

- **Exit codes**: `0` match within tolerance, `1` divergence detected, `2` usage or I/O error (including map hash mismatch).
- **Diagnostics (`qf-sim/src/compare/mod.rs`)**: On divergence, `qf-movecmp` logs every collision trace on both sides at the divergent tick (`rust-trace.txt`, `legacy-trace.txt`) and classifies the root cause into:
  - **Collision mismatch**: identical trace queries returned different fractions/planes/contents.
  - **Control-flow mismatch**: trace query sequences diverged.
  - **Movement-integration mismatch**: identical trace queries and results produced different post-tick player states.
- **`--per-step` mode & legacy `rsqrtss` parity**: Rust mirrors the legacy `_mm_rsqrt_ss` (~12-bit) path for dash normalization, acceleration speed, wall-jump speed, and crouch-slide threshold checks. Targets without SSE use the scalar `f32::sqrt` fallback. `--per-step` resets each tick from the recorded prior state to isolate true single-step discrepancies from accumulated drift.
- **Automated sample check**: `tests/movement_compare.rs` replays the 876-tick `wbomb1_sample.qfrec` against `wbomb1_sample.legacy.qfrec` (`0.0000` max position and velocity error).
