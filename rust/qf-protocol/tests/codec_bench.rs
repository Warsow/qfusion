use qf_math::{Vec3, ViewAngles};
use qf_protocol::messages::snapshot::{
    EntityVisibilityWire, InventoryWire, LocalPlayerSnap, PlayerRosterEntry, PlayerRosterPose,
    SnapshotPacket, decode_snapshot, encode_snapshot,
};
use qf_protocol::messages::usercmd::{
    UserCmd, UserCmdBatch, decode_usercmd_batch, encode_usercmd_batch,
};
use qf_protocol::types::{MAX_DATAGRAM, SlotId, SpawnCount};
use qf_sim::combat::items::Powerup;
use qf_sim::combat::{Inventory, PlayerInput, Projectile, Team, WeaponId, WeaponState};
use qf_sim::entities::MoverPose;
use qf_sim::movement::pmove::{PmType, PmoveState};
use qf_sim::movement::walk::WalkCommand;
use std::alloc::{GlobalAlloc, Layout, System};
use std::hint::black_box;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::time::Instant;

struct CountingAllocator;

static ALLOCATION_COUNT: AtomicUsize = AtomicUsize::new(0);

#[global_allocator]
static GLOBAL: CountingAllocator = CountingAllocator;

unsafe impl GlobalAlloc for CountingAllocator {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        ALLOCATION_COUNT.fetch_add(1, Ordering::Relaxed);
        unsafe { System.alloc(layout) }
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        ALLOCATION_COUNT.fetch_add(1, Ordering::Relaxed);
        unsafe { System.alloc_zeroed(layout) }
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        unsafe { System.dealloc(ptr, layout) }
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        ALLOCATION_COUNT.fetch_add(1, Ordering::Relaxed);
        unsafe { System.realloc(ptr, layout, new_size) }
    }
}

fn build_usercmd_batch() -> UserCmdBatch {
    UserCmdBatch {
        cmds: (0..4)
            .map(|i| UserCmd {
                cmd_seq: 1_000 + i,
                client_tick: 900 + i,
                walk: WalkCommand {
                    forward: if i % 2 == 0 { 0.75 } else { -0.50 },
                    right: 0.25,
                    up: -0.125,
                    special: i == 2,
                    zoom: i == 3,
                    view_angles: ViewAngles {
                        pitch: 12.0 + i as f32,
                        yaw: 135.0 + i as f32,
                        roll: i as f32 * 0.25,
                    },
                },
                weapon: PlayerInput {
                    fire: i == 1,
                    select: (i == 2).then_some(WeaponId::RocketLauncher),
                    cycle: i as i32 - 2,
                },
            })
            .collect(),
    }
}

fn build_local_inventory() -> Inventory {
    let mut inventory = Inventory::default();
    inventory.give_weapon(WeaponId::Gunblade, 0);
    inventory.give_weapon(WeaponId::RocketLauncher, 5);
    inventory.add_powerup(Powerup::Quad, 3);
    inventory.tick(WeaponId::Gunblade.def().switch_up_ms);
    assert!(inventory.request_select(WeaponId::RocketLauncher));
    inventory.begin_refire();
    assert_eq!(inventory.selected(), Some(WeaponId::Gunblade));
    assert_eq!(inventory.pending(), Some(WeaponId::RocketLauncher));
    assert_eq!(inventory.state(), WeaponState::Firing);
    inventory
}

fn build_roster_inventory() -> Inventory {
    let mut inventory = Inventory::default();
    inventory.give_weapon(WeaponId::Gunblade, 0);
    assert_eq!(inventory.state(), WeaponState::SwitchingUp);
    inventory
}

fn build_snapshot() -> SnapshotPacket {
    let mut pmove = PmoveState::new(Vec3::new(512.0, -128.0, 24.0));
    pmove.pm_type = PmType::Normal;
    pmove.velocity = Vec3::new(240.0, -64.0, 0.0);
    pmove.flags = 0x0001_0321;
    pmove.pm_time = 16;
    pmove.gravity = 850;
    pmove.delta_angles = [100, -200, 300];
    pmove.stats.features = 0x0000_0123;
    pmove.stats.no_user_control = 0;
    pmove.stats.knockback = 1;
    pmove.stats.crouch_time = 200;
    pmove.stats.zoom_time = 80;
    pmove.stats.dash_time = 24;
    pmove.stats.wall_jump_time = 40;
    pmove.stats.no_auto_attack = 0;
    pmove.stats.stun = 0;
    pmove.stats.max_speed = 320;
    pmove.stats.jump_speed = 270;
    pmove.stats.dash_speed = 410;
    pmove.stats.forward_time = 5;
    pmove.stats.crouch_slide_time = 18;
    pmove.view_angles = Vec3::new(-5.0, 135.0, 0.0);
    pmove.view_height = 28.0;
    pmove.mins = Vec3::new(-16.0, -16.0, -24.0);
    pmove.maxs = Vec3::new(16.0, 16.0, 32.0);

    SnapshotPacket {
        spawn_count: SpawnCount(std::num::NonZeroU32::new(7).unwrap()),
        server_tick: 1_024,
        base_tick: Some(1_022),
        acked_cmd_seq: 1_000,
        local_player: LocalPlayerSnap {
            pmove,
            noclip: false,
            alive: true,
            team: Team::Alpha,
            health: 100,
            armor: 50,
            can_shoot: true,
            movement_locked: false,
            is_ready: true,
            can_ready: false,
            teleport_seq: 9,
            inventory: InventoryWire::Present(build_local_inventory()),
        },
        roster_upserts: vec![PlayerRosterEntry {
            slot: SlotId::new(3).unwrap(),
            name: Some("P".into()),
            is_bot: false,
            team: Team::Beta,
            alive: true,
            ready: true,
            is_carrier: false,
            teleport_seq: 4,
            pose: Some(PlayerRosterPose {
                origin: Vec3::new(480.0, -96.0, 24.0),
                velocity: Vec3::new(80.0, 16.0, 0.0),
                yaw: 225.0,
                pitch: -3.0,
                firing_laser: false,
                health: 87,
                armor: 25,
                inventory: InventoryWire::Present(build_roster_inventory()),
            }),
        }],
        roster_removed: vec![],
        movers: vec![MoverPose {
            entity: 7,
            model: 2,
            origin: Vec3::new(640.0, 320.0, 48.0),
            angles: Vec3::new(0.0, 90.0, 1.0),
        }],
        movers_removed: Vec::new(),
        projectiles_upserted: vec![Projectile {
            id: 42,
            owner: 3,
            weapon: WeaponId::RocketLauncher,
            origin: Vec3::new(500.0, -100.0, 42.0),
            velocity: Vec3::new(900.0, 120.0, 0.0),
            age_ms: 16,
        }],
        projectiles_removed: vec![],
        entity_visibility: EntityVisibilityWire::Delta(vec![(2, true)]),
        dynamic_models_upserted: vec![],
        dynamic_models_removed: vec![],
        gametype_hud: None,
    }
}

fn ns_per_op(elapsed: std::time::Duration, iterations: usize) -> f64 {
    elapsed.as_secs_f64() * 1_000_000_000.0 / iterations as f64
}

fn average_ns(label: &str, elapsed: std::time::Duration, iterations: usize) -> f64 {
    let ns = ns_per_op(elapsed, iterations);
    println!("{label}: {ns:.3} ns/op ({iterations} iterations)");
    ns
}

#[test]
fn smoke_four_codec_paths() {
    let batch = build_usercmd_batch();
    let mut user_scratch = [0u8; MAX_DATAGRAM];
    let user_len = encode_usercmd_batch(&batch, &mut user_scratch).unwrap();
    let decoded_batch = decode_usercmd_batch(&user_scratch[..user_len]).unwrap();
    assert_eq!(decoded_batch.cmds.len(), 4);

    let snapshot = build_snapshot();
    let mut snapshot_scratch = [0u8; MAX_DATAGRAM];
    let snapshot_len = encode_snapshot(&snapshot, &mut snapshot_scratch).unwrap();
    let decoded_snapshot = decode_snapshot(&snapshot_scratch[..snapshot_len]).unwrap();
    assert_eq!(decoded_snapshot, snapshot);
}

#[test]
#[ignore = "release benchmark: run with --release --ignored --test-threads=1"]
fn release_benchmark() {
    let batch = build_usercmd_batch();
    let snapshot = build_snapshot();
    let mut user_scratch = [0u8; MAX_DATAGRAM];
    let mut snapshot_scratch = [0u8; MAX_DATAGRAM];

    let user_len = encode_usercmd_batch(&batch, &mut user_scratch).unwrap();
    let snapshot_len = encode_snapshot(&snapshot, &mut snapshot_scratch).unwrap();
    assert!(user_len <= MAX_DATAGRAM);
    assert!(snapshot_len <= MAX_DATAGRAM);
    let user_bytes = user_scratch[..user_len].to_vec();
    let snapshot_bytes = snapshot_scratch[..snapshot_len].to_vec();

    for _ in 0..2_000 {
        black_box(encode_usercmd_batch(black_box(&batch), black_box(&mut user_scratch)).unwrap());
        black_box(decode_usercmd_batch(black_box(&user_bytes)).unwrap());
        black_box(encode_snapshot(black_box(&snapshot), black_box(&mut snapshot_scratch)).unwrap());
        black_box(decode_snapshot(black_box(&snapshot_bytes)).unwrap());
    }

    const USER_ITERATIONS: usize = 100_000;
    const SNAPSHOT_ITERATIONS: usize = 20_000;

    ALLOCATION_COUNT.store(0, Ordering::SeqCst);
    for _ in 0..USER_ITERATIONS {
        black_box(encode_usercmd_batch(black_box(&batch), black_box(&mut user_scratch)).unwrap());
    }
    let user_encode_allocations = ALLOCATION_COUNT.load(Ordering::SeqCst);

    ALLOCATION_COUNT.store(0, Ordering::SeqCst);
    for _ in 0..SNAPSHOT_ITERATIONS {
        black_box(encode_snapshot(black_box(&snapshot), black_box(&mut snapshot_scratch)).unwrap());
    }
    let snapshot_encode_allocations = ALLOCATION_COUNT.load(Ordering::SeqCst);

    let start = Instant::now();
    for _ in 0..USER_ITERATIONS {
        black_box(encode_usercmd_batch(black_box(&batch), black_box(&mut user_scratch)).unwrap());
    }
    let user_encode_ns = average_ns("usercmd_encode", start.elapsed(), USER_ITERATIONS);

    let start = Instant::now();
    for _ in 0..USER_ITERATIONS {
        black_box(decode_usercmd_batch(black_box(&user_bytes)).unwrap());
    }
    let user_decode_ns = average_ns("usercmd_decode", start.elapsed(), USER_ITERATIONS);

    let start = Instant::now();
    for _ in 0..SNAPSHOT_ITERATIONS {
        black_box(encode_snapshot(black_box(&snapshot), black_box(&mut snapshot_scratch)).unwrap());
    }
    let snapshot_encode_ns = average_ns("snapshot_encode", start.elapsed(), SNAPSHOT_ITERATIONS);

    let start = Instant::now();
    for _ in 0..SNAPSHOT_ITERATIONS {
        black_box(decode_snapshot(black_box(&snapshot_bytes)).unwrap());
    }
    let snapshot_decode_ns = average_ns("snapshot_decode", start.elapsed(), SNAPSHOT_ITERATIONS);

    let allocations_zero = user_encode_allocations == 0 && snapshot_encode_allocations == 0;
    let usercmd_encode_pass = user_encode_ns < 1_000.0;
    let usercmd_decode_pass = user_decode_ns < 1_000.0;
    let snapshot_encode_pass = snapshot_encode_ns < 1_000.0;
    let snapshot_decode_pass = snapshot_decode_ns < 1_000.0;
    let timing_pass =
        usercmd_encode_pass && usercmd_decode_pass && snapshot_encode_pass && snapshot_decode_pass;
    let gate_pass = allocations_zero && timing_pass;

    if std::env::var_os("QF_CODEC_PERF_JSON").is_some() {
        println!(
            "{{\"release\":true,\"iterations\":{{\"usercmd_encode\":{USER_ITERATIONS},\"usercmd_decode\":{USER_ITERATIONS},\"snapshot_encode\":{SNAPSHOT_ITERATIONS},\"snapshot_decode\":{SNAPSHOT_ITERATIONS}}},\"ns_per_op\":{{\"usercmd_encode\":{user_encode_ns:.3},\"usercmd_decode\":{user_decode_ns:.3},\"snapshot_encode\":{snapshot_encode_ns:.3},\"snapshot_decode\":{snapshot_decode_ns:.3}}},\"allocations\":{{\"usercmd_encode\":{user_encode_allocations},\"snapshot_encode\":{snapshot_encode_allocations}}},\"fixture_sizes\":{{\"usercmd_bytes\":{user_len},\"snapshot_bytes\":{snapshot_len},\"usercmd_scratch_bytes\":{MAX_DATAGRAM},\"snapshot_scratch_bytes\":{MAX_DATAGRAM}}},\"environment\":{{\"os\":\"{}\",\"arch\":\"{}\",\"pointer_width\":{},\"debug_assertions\":{},\"test_threads\":1}},\"gates\":{{\"allocations_zero\":{allocations_zero},\"usercmd_encode_lt_1000ns\":{usercmd_encode_pass},\"usercmd_decode_lt_1000ns\":{usercmd_decode_pass},\"snapshot_encode_lt_1000ns\":{snapshot_encode_pass},\"snapshot_decode_lt_1000ns\":{snapshot_decode_pass},\"passed\":{gate_pass}}}}}",
            std::env::consts::OS,
            std::env::consts::ARCH,
            usize::BITS,
            cfg!(debug_assertions),
        );
    }

    assert_eq!(
        user_encode_allocations, 0,
        "usercmd encode allocated {user_encode_allocations} times"
    );
    assert_eq!(
        snapshot_encode_allocations, 0,
        "snapshot encode allocated {snapshot_encode_allocations} times"
    );
    assert!(
        usercmd_encode_pass,
        "usercmd encode {user_encode_ns:.3} ns/op is not below 1000 ns/op"
    );
    assert!(
        usercmd_decode_pass,
        "usercmd decode {user_decode_ns:.3} ns/op is not below 1000 ns/op"
    );
    assert!(
        snapshot_encode_pass,
        "snapshot encode {snapshot_encode_ns:.3} ns/op is not below 1000 ns/op"
    );
    assert!(
        snapshot_decode_pass,
        "snapshot decode {snapshot_decode_ns:.3} ns/op is not below 1000 ns/op"
    );
}
