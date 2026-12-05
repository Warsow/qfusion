//! Deterministic, bounded, sans-I/O wire protocol for qfusion sessions.
//!
//! Version 3 uses explicit, stable one-byte discriminants and big-endian integers
//! and IEEE-754 `f32` bit patterns. It adds attributed movement and trigger
//! events, directed damage feedback, and recipient-specific hit confirmation.
//! Encoders reject non-finite floats and invalid values rather than normalizing
//! or silently clamping them. Decoders reject
//! unknown tags, malformed lengths, invalid UTF-8, and trailing bytes.
//!
//! Datagrams are limited to 1,200 bytes including the 28-byte header (at most
//! 1,172 payload bytes). Reliable messages are limited to 65,536 bytes; strings
//! to 4,096 UTF-8 bytes; collections to 1,024 elements; player slots to 64; and
//! user-command batches to one through four commands. Snapshot fragmentation is
//! limited to four datagrams. Individual structures may impose stricter limits.
//! Lengths and counts are checked before slicing, arithmetic, or allocation.
//! Session payload flag bits 0 and 1 mark packet/reliable ACK fields as valid;
//! bit 2 (`SESSION_FLAG_FROM_SERVER`) identifies server-originated datagrams,
//! while bits 3–7 are reserved and must be zero. Client-to-server endpoints
//! clear this direction bit, and server-to-client endpoints and standalone
//! snapshot datagrams set it. Receivers reject reserved bits and direction
//! mismatches before mutating session state.
//!
//! This crate performs no socket I/O and consults no ambient clock. Time-dependent
//! session operations receive caller-supplied monotonic timestamps, making the
//! protocol logic deterministic and suitable for in-memory testing. Callers own
//! transport, peer binding, and scheduling; protocol validation does not provide
//! cryptographic authentication.

//! ## QFNP v3 snapshot body and CMP1 encoding
//!
//! Snapshot-body integers and `f32` bit patterns are big-endian. A `bool` is
//! one byte (`0` or `1`); strings are a big-endian `u16` UTF-8 byte length
//! followed by the bytes; and every collection starts with a big-endian `u16`
//! element count. A `Vec3` is three consecutive `f32`s (`x`, `y`, `z`). The
//! body fields are serialized in this exact order:
//!
//! 1. `spawn_count` (`u32`), `server_tick` (`u32`), `base_tick` (option tag
//!    `0` = absent/full snapshot; `1` = followed by the baseline tick `u32`),
//!    and `acked_cmd_seq` (`u32`). A present base identifies the exact retained
//!    snapshot from which this delta must be reconstructed.
//! 2. `local_player` (layout below).
//! 3. `roster_upserts` (count and entries), then `roster_removed` (count and
//!    `SlotId` bytes).
//! 4. `movers` (count and entries), then `movers_removed` (count and `u32`
//!    entity IDs).
//! 5. `projectiles_upserted` (count and entries), then `projectiles_removed`
//!    (count and `u32` IDs).
//! 6. `entity_visibility` (tagged layout below).
//! 7. `dynamic_models_upserted` (count and entries), then
//!    `dynamic_models_removed` (count and `u32` IDs).
//! 8. `gametype_hud` (option tag and, when present, its tagged value).
//!
//! The wire order deliberately puts each upsert/record collection before its
//! corresponding removals. During materialization, the receiver instead applies
//! removals first and then upserts/records, separately for roster, movers,
//! projectiles, and dynamic models. Delta reconstruction uses only the exact
//! named baseline; if it is unavailable or required inherited data is missing,
//! the receiver requests a full snapshot.
//!
//! ### Nested snapshot layouts
//!
//! `local_player` is `PmoveState`, then `noclip`, `alive`, `team`, `health`
//! (`i16`), `armor` (`i16`), `can_shoot`, `movement_locked`, `is_ready`,
//! `can_ready`, `teleport_seq` (`u8`), and `inventory` (`InventoryWire`). The
//! `PmoveState` order is `pm_type`, `origin`, `velocity`, `flags` (`u32`),
//! `pm_time` (`i32`), `gravity` (`i32`), three `delta_angles` (`i16`),
//! `stats.features` (`u32`), then `stats.no_user_control`, `knockback`,
//! `crouch_time`, `zoom_time`, `dash_time`, `wall_jump_time`, `no_auto_attack`,
//! `stun`, `max_speed`, `jump_speed`, `dash_speed`, `forward_time`, and
//! `crouch_slide_time` (each `i32`), followed by `view_angles` (`Vec3`),
//! `view_height` (`f32`), `mins` (`Vec3`), and `maxs` (`Vec3`).
//!
//! A roster entry is `slot` (`u8`), optional `name`, `is_bot`, `team`, `alive`,
//! `ready`, `is_carrier`, `teleport_seq` (`u8`), then optional `pose`. A present
//! pose is `origin` (`Vec3`), `velocity` (`Vec3`), `yaw` (`f32`), `pitch`
//! (`f32`), `firing_laser`, `health` (`i16`), `armor` (`i16`), and
//! `inventory` (`InventoryWire`). An absent pose explicitly clears spatial
//! state; it is not inherited. A missing roster name is used only in deltas and
//! inherits that player's name from the named baseline.
//!
//! A mover is `entity` (`u32`), `model` (`u32`), `origin` (`Vec3`), and
//! `angles` (`Vec3`). A projectile is `id` (`u32`), `owner` (`u32`), `weapon`
//! (weapon tag), `origin` (`Vec3`), `velocity` (`Vec3`), and `age_ms` (`u32`).
//! A dynamic model is `id` (`u32`), `origin` (`Vec3`), `yaw_degrees` (`f32`),
//! `model_path` (string), and optional `skin` (string).
//!
//! Visibility tag `0` is `FullBitset`: `lump_count` (`u16`), a `u16` byte
//! count, then the bitset (exactly `ceil(lump_count / 8)` bytes, with unused
//! high bits zero). Tag `1` is `Delta`: a `u16` change count, then each change
//! as `lump_index` (`u16`) and `visible` (`bool`). Full bitsets are for full
//! snapshots; visibility deltas require a baseline.
//!
//! `gametype_hud` uses option tag `0` for absent and `1` for present. Its value
//! uses tag `0` for `Freeplay` followed by `can_shoot` (`bool`), or tag `1` for
//! `Bomb`. A bomb value is `match_state` (string), `round_state` (string),
//! `round` (`i32`), `clock_ms` (`i32`), two scores (`i32` each), `attacker`
//! (`bool`), `carrying` (`bool`), `bomb` (string), optional `bomb_origin`
//! (`Vec3`), `site` (string), `plant_site` (string), `progress` (`f32`),
//! `winner` (`i8`), then `can_shoot`, `ready`, `carrier_pref`, and `spectating`
//! (`bool` each). An absent HUD in a delta leaves the baseline HUD unchanged.
//!
//! ### Decoder tags
//!
//! Option tags used for `base_tick`, roster `name`/`pose`, model `skin`, bomb
//! `bomb_origin`, and `gametype_hud` accept only `0` (absent) and `1` (present).
//! `InventoryWire` accepts `0` = `Absent`, `1` = `Unchanged` (only with a
//! baseline), and `2` = `Present` followed by an inventory. The inventory field
//! order is ten ammo `u32`s in weapon-ID order, three powerup-seconds `u32`s
//! (`Quad`, `Warshell`, `Regen`), ten ownership booleans in that same weapon
//! order, optional `selected` weapon, optional `pending` weapon, `WeaponState`
//! tag, remaining-state time (`u32`), and `infinite_ammo` (`bool`). Each weapon
//! option accepts tag `0` = none or `1` followed by a weapon tag. Weapon tags
//! `0`–`9` are respectively `Gunblade`, `Machinegun`, `Riotgun`,
//! `GrenadeLauncher`, `RocketLauncher`, `Plasmagun`, `Lasergun`, `Electrobolt`,
//! `Shockwave`, and `Instagun`.
//!
//! `team` tags `0`, `1`, and `2` mean `Alpha`, `Beta`, and `Spectator`.
//! `pm_type` tags `0`–`4` mean `Normal`, `Spectator`, `Gib`, `Freeze`, and
//! `Chasecam`. The inventory state decoder accepts `0` = `Ready`, `1` =
//! `Firing`, `3` = `SwitchingUp`, and `4` = `SwitchingDown`; tag `2` (`Reloading`)
//! and all other state tags are rejected. Visibility and HUD variant decoders
//! accept only tags `0` and `1`. Unknown tags and booleans other than `0` or `1`
//! are rejected.
//!
//! ### CMP1 snapshot-body encoding
//!
//! The optional eight-byte prefix is the literal byte sequence
//! `\0\0\0\0CMP1` (four zero bytes followed by ASCII `CMP1`). The bytes after
//! it use this protocol's custom literal/zero-run encoding, not zstd. The
//! encoder tries this encoding only for a delta with at least three roster
//! upserts, and emits the prefixed result only when it is shorter than the raw
//! body. The decoder treats any body starting with this marker as encoded.
//!
//! In the token stream, controls `0x00`–`0x7f` introduce a literal of
//! `control + 1` bytes. Control `0xff` is followed by a `u8` zero-run length.
//! The encoder emits zero runs of 4–131 bytes and literals of 1–128 bytes; the
//! decoder accepts any zero-run length representable by that byte. The decoder
//! also accepts controls `0x80`–`0xfe` as back-references: the copied length is
//! `(control & 0x7f) + 4`, followed by a little-endian `u16` distance into
//! already-decoded output. The encoder does not emit these back-reference
//! controls. The decoder rejects truncated tokens, zero or out-of-range
//! back-reference distances, and output beyond the bounded snapshot buffer.
//!
//! These rules are the QFNP v3 snapshot contract; v2 wire layouts are not
//! compatible and are rejected before payload decoding. The server recognizes only
//! a structurally valid legacy v2 Hello for its bounded, non-amplifying
//! VersionMismatch response; it does not decode v2 session payloads as v3.
//!
/// Session payload flag identifying datagrams sent from server to client.
pub const SESSION_FLAG_FROM_SERVER: u8 = 0x04;

pub mod codec;
pub mod driver;
pub mod messages;
pub mod sim_codec;
pub mod types;

pub use codec::{PacketHeader, PacketKind, decode_header, encode_header};
pub use driver::*;
pub use messages::*;
pub use types::*;
