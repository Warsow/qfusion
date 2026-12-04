# Content Pipeline, Assets, and Planned Map IR

All asset parsing and content resolution live in `qf-content/src/`; the top-level layout groups IQM models and stock asset references under `qf-content/src/{iqm,assets}/` and runs on the CPU without GPU or window dependencies. `qf-render` owns GPU resource creation; `qf-client` supplies the window surface and verified assets.

---

## Current Content Pipeline (`qf-content`)

| Module | Responsibility |
|---|---|
| `qf-content/src/assets/` | Owns mounted `Vfs` state, canonical stock paths, typed asset references, shader loading, and cached CPU-side images, mip chains, and MD3 models. Stock entity models are resolved here so spawning systems and renderers share identical references. The active client session carries its verified `Arc<AssetManager>` into rendering and audio; GPU caches remain renderer-owned. |
| `qf-content/src/vfs.rs` | Case-insensitive virtual filesystem over `.pk3` zip archives (mounted alphabetically; later mounts override earlier ones) and loose filesystem directories (preventing `..` traversal). Shared by world rendering and `qf-audio`. |
| `qf-content/src/bsp/` | Bounded binary reader for `FBSP` v1 (Qfusion, 18 lumps) and `IBSP` v46/47 (Quake 3, 17 lumps). Validates lump bounds, alignments, cross-lump indices, plane finiteness, and node cycles; `RBSP` is detected and rejected cleanly. |
| `qf-content/src/bsp/entities.rs` | Quake entity text parser supporting quoted escapes and line/block comments while preserving file order (`Vec<Entity>`). |
| `qf-content/src/bsp/patch.rs` | Bezier curve tessellator shared by world rendering (`RENDER_SUBDIVISIONS = 5`, grouped by `lod_mins`/`lod_maxs` so adjacent patches share edge vertices) and collision (`COLLISION_SUBDIVISIONS = 16` facet generation). |
| `qf-content/src/bsp/lightmap.rs` | Decodes baked lightmap blocks (`512x512` for `FBSP`, `128x128` for `IBSP`, light style 0), packs a single 2D `LightmapAtlas`, and remaps surface UVs. |
| `qf-content/src/bsp/lightgrid.rs` | Decodes `IBSP` 8-byte `dgridlight_t` cells and `FBSP` 30-byte `rdgridlight_t` multi-style cells + `u16` `lightarray` indirection using `worldspawn` `gridsize` (default `64x64x128`), performing trilinear `LightGrid::sample` (`R_LightForOrigin`) to light dynamic MD3 props. |
| `qf-content/src/shader.rs` | Parses `scripts/*.shader` across the VFS (first definition wins) and synthesizes implicit diffuse + lightmap shaders for unscripted material names. |
| `qf-content/src/image.rs` | Probes `.tga`, `.jpg`, `.png`, and `.ktx` in legacy order; sniffs KTX1 magic bytes even when stored under `.tga`; includes a custom TGA fallback for 24-bit stock images carrying non-zero alpha descriptor bits; decodes KTX1 ETC1/ETC2/BC1–3 (`texture2ddecoder`) and uncompressed 8-bit formats (`ALPHA8`, `LUMINANCE8`, `LUMINANCE8_ALPHA8`, RGB/RGBA/BGR/BGRA); builds 2x2 box-filtered mip chains when KTX mips are incomplete; provides built-in `$whiteimage`, `*black`, `*grey`, and a magenta/dark checkerboard fallback for missing assets. |
| `qf-content/src/md3.rs` | Headless `IDP3` v15 MD3 parser decoding frames, attachment tags (`Md3Tag` with `Mat3` orientation), multi-surface triangle meshes, UVs, and packed 16-bit lat/long normals. |
| `qf-content/src/map/flags.rs` | Canonical `u32` `CONTENTS_*`, `MASK_*`, and `SURF_*` constants shared across `bsp`, `pmove`, and `qf-client`. |

### ECS Asset Registration

`qf-sim::MapEntities` registers the static stock model/shader/sound catalog as an ECS
resource and attaches per-entity model requirements during map spawn. Public query
methods expose `AssetReference` and `EntityAssetRequirements` values in stable
entity-lump order; Bevy ids remain private. Renderer code consumes these declarations
to build props and GPU resources, while audio consumes the registered sound paths for
startup preload. The references are not part of deterministic simulation hashing.

### Supported Quake / Warsow Shader Subset

`qf-content/src/shader.rs` supports `template` (`$1..$N` expansion), `map`, `clampmap`, `animmap`, `animclampmap`, `material` (diffuse stage lit by lightmap), `celshade` (diffuse base map), `blendfunc` (explicit factor pairs plus `add`, `filter`, `blend`, `decal`, `filterlighting`), `alphafunc` (`GT0`, `LT128`, `GE128`), `rgbgen` (`identity`, `lightingidentity`, `const`, `entity`, `vertex`, `exactvertex`, `oneminusvertex`, `wave`, `colorwave`, `teamcolor`/`teamcolorwave`), `alphagen` (`identity`, `entity`, `const`, `vertex`, `wave`, `distanceramp` far value), `tcgen` (`base`, `lightmap`, `environment`, `vector`), `tcmod` (`scroll`, `scale`, `rotate`, `stretch`, `transform`, `turb`), `depthwrite`, `depthfunc`, `polygonoffset`, `cull`, `sort`, `surfaceparm` (`sky`, `nodraw`, `skip`, `trans`, `nonsolid`, `nolightmap`, `fog`, `water`), `skyparms` (far box), and `if`/`endif` conditionals.

Editor-only and deliberately unsupported directives (`qer_*`, `q3map_*`, etc.) are listed in explicit ignore tables so remaining parser warnings highlight genuine content typos.

### Auditing Official Content

`world-audit` (`rust/qf-sim/src/bin/world-audit.rs`) mounts a `basewsw` directory and validates every map pack headlessly:

```sh
cargo run --release -p qf-sim --bin world-audit -- "<basewsw>" --verbose
```

Across the **38 official Warsow 2.1 maps**:

- **Unreadable textures**: `0`.
- **Shader warnings**: `15` unique warnings across all packs, all caused by upstream shader typos (`identitiy`, `sutfaceparm`, `rbggen`, etc.) that the C++ engine also rejects.
- **Missing textures**: `13` unique entries (`noshader` and genuinely absent upstream references such as `textures/facility/concrete3`), rendered with the diagnostic checkerboard texture and logged once.
- **Missing sounds**: `sounds/world/tele_out` is absent from stock Warsow packs (`qf-client` registers an opt-in fallback to `sounds/world/tele_in` and logs the substitution once).

---

## Planned Map IR Architecture

### Why Decouple `Bsp`

Today `&Bsp` and its raw lump structs (`Face`, `Model`, `ShaderRef`, `bsp::entities::Entity`) are passed directly into `qf-client`, `qf-server` rule/simulation setup, `SpeakerSet`, `MoverSounds`, and tests. Introducing a format-agnostic **Map IR (`MapIr`)** between format loaders and engine subsystems achieves four goals:

1. Allow maps to come from `FBSP`, `IBSP`, `RBSP`, Quake 1 BSP, `.map` brush sources, or `glTF`/OBJ without changing simulation, rendering, or audio code.
2. Keep `FBSP` and `IBSP` collision **bit-identical** (`f32::to_bits()` parity on traces and movement recordings).
3. Separate collision, rendering, lighting, and entity sections so headless servers and `qf-movecmp` skip render/lightmap data altogether.
4. Support versioned binary caching (`QFMIR`) and a future editable authoring layer (`MapDocument`).

### `MapIr` Structure & Canonical Frame

`MapIr` uses Quake's canonical coordinate frame—right-handed, `+X` forward, `+Y` left, `+Z` up, in unscaled Warsow game units (`f32`)—so `pmove` constants (`DIST_EPSILON = 1/32`, `STEP_SIZE = 18`) never incur runtime unit-conversion rounding. Loaders for foreign conventions (for example `glTF` Y-up meters) convert at import time and record the source provenance in `MapHeader`.

```text
MapIr {
  header:     MapHeader            // ir_version, source format/hash, loader id/version, bounds
  materials:  Vec<MaterialRef>     // VFS material name + canonical ContentFlags / SurfaceFlags
  submodels:  Vec<Submodel>        // SubmodelId(0) = world; inline brush/mesh ranges
  collision:  CollisionIr          // planes, brushes, brush_sides, patch control grids, optional BSP tree
  render:     RenderIr             // surfaces, vertices (surface-local lm_uv), patch control grids
  lighting:   LightingIr           // format-independent lightmap images + rects, lightgrid, styles
  entities:   EntityIr             // file-ordered key/value MapEntity list + resolved SubmodelId
  vis:        Option<VisIr>        // optional PVS cluster/portal data for client culling
  assets:     Vec<AssetRef>        // external texture/shader/sound/model dependencies for auditing & cache keys
}
```

### Three Engine Adapters

Downstream subsystems consume narrow adapter outputs rather than reading `MapIr` directly:

```mermaid
flowchart LR
  Loader["MapLoader (FBSP / IBSP / glTF / .map)"] --> IR[MapIr]
  IR --> CA["CollisionAdapter -> impl CollisionWorld"]
  IR --> EA["EntityAdapter -> &[MapEntity] + SubmodelTable"]
  IR --> RA["RenderAdapter -> WorldMesh + LightmapAtlas + MaterialTable"]
  CA --> SIM["Sim: pmove, MoverWorld, triggers, weapons"]
  EA --> SIM
  EA --> AUD["SpeakerSet / MoverSounds"]
  RA --> CLI["qf-client wgpu Renderer"]
```

- **Patch tessellation stays in adapters**: `MapIr` stores raw Bezier control grids; `CollisionAdapter` derives `COLLISION_SUBDIVISIONS = 16` facets and `RenderAdapter` tessellates `RENDER_SUBDIVISIONS = 5` meshes using the single shared implementation so float results cannot drift.
- **`CollisionWorld` trait**: Unifies `PmoveWorld` (static world trace + `point_contents`) and `BrushModels` (`model_bounds`, `box_touches_model`, `trace_model`), returning `MaterialId` and canonical `ContentFlags`/`SurfaceFlags` (`qf-content/src/map/flags.rs`).

### Incremental Rollout Plan

1. **Canonical flags (`qf-content/src/map/flags.rs`)** — *Completed*.
2. **Trait & type seams**: Merge `PmoveWorld` + `BrushModels` into `CollisionWorld`; introduce `MapEntity`, `SubmodelId`, and `MaterialId` so `qf-client`, `Sim`, `qf-server`, and `qf-audio` can drop direct `&Bsp` coupling.
3. **`MapIr` + `FBSP` converter**: Populate `MapIr` from `Bsp::parse` and prove bit-identical traces and `WorldMesh` output across all 38 official maps.
4. **Adapter cutover & validation**: Move collision, mesh/lightmap packing, and `world-audit` / `bsp-inspect` onto `MapIr` with structural and semantic `validate(&MapIr)` diagnostics.
5. **Binary cache & loader registry**: Add sectioned `QFMIR` serialization keyed by `(source_hash, loader_id, loader_version, ir_version, options)` (`--no-map-cache` CI check), stackable `AssetSource`s in `Vfs`, `LoaderRegistry` (`FBSP`, `IBSP`, then `glTF`/`.map`), dev-only client material hot-reload, and a source-authoritative `MapDocument` editing layer above `MapIr`.
