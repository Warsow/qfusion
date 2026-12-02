//! Unreliable user-command batch wire message.
//!
//! Version 2 encodes each command in declaration order. The batch is prefixed
//! by a big-endian `u16` count and is limited to one through four commands.
//! Encoding writes into caller-owned storage without allocating.
use crate::codec::{WireReader, WireWriter};
use crate::sim_codec::{
    read_player_input, read_walk_command, write_player_input, write_walk_command,
};
use crate::types::{MAX_RELIABLE_MESSAGE, MAX_USERCMD_BATCH, ProtocolError};
use qf_sim::combat::PlayerInput;
use qf_sim::movement::walk::WalkCommand;

/// One client simulation command.
#[derive(Clone, Debug)]
pub struct UserCmd {
    pub cmd_seq: u32,
    pub client_tick: u32,
    pub walk: WalkCommand,
    pub weapon: PlayerInput,
}
/// A batch of one to four client commands.
#[derive(Clone, Debug)]
pub struct UserCmdBatch {
    pub cmds: Vec<UserCmd>,
}
fn invalid(field: &'static str) -> ProtocolError {
    ProtocolError::InvalidField(field)
}
fn validate(batch: &UserCmdBatch) -> Result<(), ProtocolError> {
    if !(1..=MAX_USERCMD_BATCH).contains(&batch.cmds.len()) {
        return Err(invalid("usercmd.count"));
    }
    for cmd in &batch.cmds {
        for (field, axis) in [
            ("usercmd.forward", cmd.walk.forward),
            ("usercmd.right", cmd.walk.right),
            ("usercmd.up", cmd.walk.up),
        ] {
            if !axis.is_finite() || !(-1.0..=1.0).contains(&axis) {
                return Err(invalid(field));
            }
        }
        if !(i8::MIN as i32..=i8::MAX as i32).contains(&cmd.weapon.cycle) {
            return Err(invalid("usercmd.cycle"));
        }
    }
    Ok(())
}
/// Encode a user-command batch into caller-owned storage without heap allocation.
pub fn encode_usercmd_batch(msg: &UserCmdBatch, out: &mut [u8]) -> Result<usize, ProtocolError> {
    validate(msg)?;
    let mut w = WireWriter::new(out);
    w.write_u16(u16::try_from(msg.cmds.len()).map_err(|_| invalid("usercmd.count"))?)?;
    for cmd in &msg.cmds {
        w.write_u32(cmd.cmd_seq)?;
        w.write_u32(cmd.client_tick)?;
        write_walk_command(&mut w, &cmd.walk)?;
        write_player_input(&mut w, &cmd.weapon)?;
    }
    Ok(w.position())
}
/// Decode a batch, bounding its count and available bytes before allocation.
pub fn decode_usercmd_batch(bytes: &[u8]) -> Result<UserCmdBatch, ProtocolError> {
    if bytes.len() > MAX_RELIABLE_MESSAGE {
        return Err(invalid("usercmd.length"));
    }
    let mut r = WireReader::new(bytes);
    let count = usize::from(r.read_u16()?);
    if !(1..=MAX_USERCMD_BATCH).contains(&count) {
        return Err(invalid("usercmd.count"));
    }
    const MIN_COMMAND_BYTES: usize = 37;
    let Some(minimum) = count.checked_mul(MIN_COMMAND_BYTES) else {
        return Err(invalid("usercmd.count"));
    };
    if minimum > r.remaining() {
        return Err(ProtocolError::Truncated);
    }
    let mut cmds = Vec::with_capacity(count);
    for _ in 0..count {
        cmds.push(UserCmd {
            cmd_seq: r.read_u32()?,
            client_tick: r.read_u32()?,
            walk: read_walk_command(&mut r)?,
            weapon: read_player_input(&mut r)?,
        });
    }
    r.finish()?;
    let batch = UserCmdBatch { cmds };
    validate(&batch)?;
    Ok(batch)
}

#[cfg(test)]
mod tests {
    use super::*;
    use qf_math::ViewAngles;
    use qf_sim::combat::WeaponId;
    fn batch() -> UserCmdBatch {
        UserCmdBatch {
            cmds: (0..4)
                .map(|i| UserCmd {
                    cmd_seq: 100 + i,
                    client_tick: 200 + i,
                    walk: WalkCommand {
                        forward: if i % 2 == 0 { 1.0 } else { -1.0 },
                        right: 0.25,
                        up: -0.5,
                        special: i == 2,
                        zoom: i == 3,
                        view_angles: ViewAngles {
                            pitch: i as f32 + 1.0,
                            yaw: i as f32 + 2.0,
                            roll: i as f32 + 3.0,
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
    fn encode(batch: &UserCmdBatch) -> Vec<u8> {
        let mut bytes = vec![0; 1024];
        let n = encode_usercmd_batch(batch, &mut bytes).unwrap();
        bytes.truncate(n);
        bytes
    }
    #[test]
    fn four_command_round_trip_preserves_every_field() {
        let expected = batch();
        let actual = decode_usercmd_batch(&encode(&expected)).unwrap();
        assert_eq!(actual.cmds.len(), expected.cmds.len());
        for (a, e) in actual.cmds.iter().zip(&expected.cmds) {
            assert_eq!(a.cmd_seq, e.cmd_seq);
            assert_eq!(a.client_tick, e.client_tick);
            assert_eq!(a.walk.forward, e.walk.forward);
            assert_eq!(a.walk.right, e.walk.right);
            assert_eq!(a.walk.up, e.walk.up);
            assert_eq!(a.walk.special, e.walk.special);
            assert_eq!(a.walk.zoom, e.walk.zoom);
            assert_eq!(a.walk.view_angles.pitch, e.walk.view_angles.pitch);
            assert_eq!(a.walk.view_angles.yaw, e.walk.view_angles.yaw);
            assert_eq!(a.walk.view_angles.roll, e.walk.view_angles.roll);
            assert_eq!(a.weapon.fire, e.weapon.fire);
            assert_eq!(a.weapon.select, e.weapon.select);
            assert_eq!(a.weapon.cycle, e.weapon.cycle);
        }
    }
    #[test]
    fn invalid_count_axes_cycle_angles_and_short_output_fail() {
        let mut value = batch();
        value.cmds.clear();
        assert!(encode_usercmd_batch(&value, &mut [0; 128]).is_err());
        value = batch();
        value.cmds[0].walk.forward = 1.01;
        assert!(encode_usercmd_batch(&value, &mut [0; 128]).is_err());
        value = batch();
        value.cmds[0].walk.view_angles.roll = f32::NAN;
        assert!(encode_usercmd_batch(&value, &mut [0; 128]).is_err());
        value = batch();
        value.cmds[0].weapon.cycle = 128;
        assert!(encode_usercmd_batch(&value, &mut [0; 128]).is_err());
        assert_eq!(
            encode_usercmd_batch(&batch(), &mut [0; 1]),
            Err(ProtocolError::BufferFull)
        );
    }
    #[test]
    fn decoder_rejects_bad_counts_boolean_axis_and_trailing_or_truncated_data() {
        assert!(decode_usercmd_batch(&[0, 0]).is_err());
        assert!(decode_usercmd_batch(&[0, 5]).is_err());
        let bytes = encode(&batch());
        for end in 0..bytes.len() {
            assert!(decode_usercmd_batch(&bytes[..end]).is_err());
        }
        let mut trailing = bytes.clone();
        trailing.push(0);
        assert!(decode_usercmd_batch(&trailing).is_err());
        let mut bad = bytes.clone();
        bad[2 + 8 + 12] = 2;
        assert!(decode_usercmd_batch(&bad).is_err());
        let mut bad = bytes;
        bad[2 + 8..2 + 12].copy_from_slice(&2.0f32.to_bits().to_be_bytes());
        assert!(decode_usercmd_batch(&bad).is_err());
    }
}
