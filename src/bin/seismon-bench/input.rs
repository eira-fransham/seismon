//! The player's input during a benchmark: scripted, or replayed from a recording.
//!
//! Recordings are text, one movement command per line (per client frame, or per server tick for
//! headless runs):
//!
//! ```text
//! <delta secs> <pitch> <yaw> <roll> <forward> <side> <up> <button bits> <impulse>
//! ```
//!
//! Lines starting with `#` are comments.

use std::{
    io::{BufRead as _, Write as _},
    path::{Path, PathBuf},
    str::FromStr,
    time::Duration,
};

use seismon::{
    common::net::{ButtonFlags, ClientCmd},
    headless::{scripted_move, spin_move},
};
use seismon_utils::QAngles;

/// The player's input during a run.
#[derive(Debug, Clone)]
pub enum InputMode {
    /// No input (for the client bench, the real keyboard and mouse, so don't touch them).
    Idle,
    /// Walk, strafe, jump, shoot and turn in a cycle that stays roughly in place.
    Scripted,
    /// Stand still and turn a full circle over the run.
    Spin,
    /// Replay a recording made with `--record-input`.
    Replay(PathBuf),
}

impl FromStr for InputMode {
    type Err = String;

    fn from_str(s: &str) -> Result<Self, String> {
        match s {
            "idle" => Ok(Self::Idle),
            "scripted" => Ok(Self::Scripted),
            "spin" => Ok(Self::Spin),
            _ => match s.strip_prefix("replay:") {
                Some(path) => Ok(Self::Replay(path.into())),
                None => Err(format!(
                    "unknown input {s:?}: expected idle, scripted, spin or replay:<file>"
                )),
            },
        }
    }
}

/// Produces the input for each frame or tick.
pub struct InputSource {
    mode: InputMode,
    recording: Vec<ClientCmd>,
    /// How many frames or ticks a full turn takes, for [`InputMode::Spin`].
    spin_period: usize,
}

impl InputSource {
    pub fn new(mode: InputMode, spin_period: usize) -> Result<Self, String> {
        let recording = match &mode {
            InputMode::Replay(path) => read_recording(path)?,
            _ => Vec::new(),
        };
        Ok(Self { mode, recording, spin_period })
    }

    /// The input for frame or tick `n` (counted from the start of the warmup), or `None` to send
    /// nothing scripted.
    pub fn get(&self, n: usize, tick_len: Duration) -> Option<ClientCmd> {
        match &self.mode {
            InputMode::Idle => None,
            InputMode::Scripted => Some(scripted_move(n, tick_len)),
            InputMode::Spin => Some(spin_move(n, self.spin_period, tick_len)),
            // Stand still once the recording ends.
            InputMode::Replay(_) => self.recording.get(n).cloned().or_else(|| {
                self.recording.last().map(|last| match last.clone() {
                    ClientCmd::Move { delta_time, angles, .. } => ClientCmd::Move {
                        delta_time,
                        angles,
                        fwd_move: 0,
                        side_move: 0,
                        up_move: 0,
                        button_flags: ButtonFlags::empty(),
                        impulse: 0,
                    },
                    other => other,
                })
            }),
        }
    }

    /// The number of commands in the recording being replayed, if any.
    pub fn recording_len(&self) -> Option<usize> {
        matches!(self.mode, InputMode::Replay(_)).then_some(self.recording.len())
    }
}

fn read_recording(path: &Path) -> Result<Vec<ClientCmd>, String> {
    let file = std::fs::File::open(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let mut out = Vec::new();
    for (i, line) in std::io::BufReader::new(file).lines().enumerate() {
        let line = line.map_err(|e| format!("{}: {e}", path.display()))?;
        let line = line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        out.push(parse_line(line).map_err(|e| format!("{}:{}: {e}", path.display(), i + 1))?);
    }
    Ok(out)
}

fn parse_line(line: &str) -> Result<ClientCmd, String> {
    let fields = line.split_whitespace().collect::<Vec<_>>();
    let [dt, pitch, yaw, roll, fwd, side, up, buttons, impulse] = fields[..] else {
        return Err(format!("expected 9 fields, found {}", fields.len()));
    };
    let f = |s: &str| s.parse::<f32>().map_err(|e| format!("{s:?}: {e}"));
    let i = |s: &str| s.parse::<i32>().map_err(|e| format!("{s:?}: {e}"));
    let u = |s: &str| s.parse::<u32>().map_err(|e| format!("{s:?}: {e}"));

    Ok(ClientCmd::Move {
        delta_time: Duration::from_secs_f32(f(dt)?.max(0.)),
        angles: QAngles { pitch_deg: f(pitch)?, yaw_deg: f(yaw)?, roll_deg: f(roll)? },
        fwd_move: i(fwd)?,
        side_move: i(side)?,
        up_move: i(up)?,
        button_flags: ButtonFlags::from_bits_truncate(u(buttons)? as _),
        impulse: u(impulse)?,
    })
}

/// Formats a movement command as a line of a recording, or `None` if it isn't one.
pub fn format_line(cmd: &ClientCmd) -> Option<String> {
    let ClientCmd::Move { delta_time, angles, fwd_move, side_move, up_move, button_flags, impulse } =
        cmd
    else {
        return None;
    };
    Some(format!(
        "{:.6} {} {} {} {fwd_move} {side_move} {up_move} {} {impulse}",
        delta_time.as_secs_f32(),
        angles.pitch_deg,
        angles.yaw_deg,
        angles.roll_deg,
        button_flags.bits(),
    ))
}

/// Writes movement commands to a recording.
pub struct Recorder(std::io::BufWriter<std::fs::File>);

impl Recorder {
    pub fn create(path: &Path) -> Result<Self, String> {
        let file = std::fs::File::create(path).map_err(|e| format!("{}: {e}", path.display()))?;
        let mut out = std::io::BufWriter::new(file);
        let _ = writeln!(
            out,
            "# seismon-bench input recording: dt pitch yaw roll fwd side up buttons impulse"
        );
        Ok(Self(out))
    }

    pub fn record(&mut self, cmd: &ClientCmd) {
        if let Some(line) = format_line(cmd) {
            let _ = writeln!(self.0, "{line}");
        }
    }

    pub fn flush(&mut self) {
        let _ = self.0.flush();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn lines_round_trip() {
        let cmd = scripted_move(52, Duration::from_millis(14));
        let line = format_line(&cmd).unwrap();
        let parsed = parse_line(&line).unwrap();
        assert_eq!(format_line(&parsed).unwrap(), line);
    }
}
