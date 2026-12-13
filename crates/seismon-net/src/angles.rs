//! Euler angles in Quake's convention, as sent over the network.

use std::ops::{Add, Mul};

use bevy_math::{EulerRot, Mat3, Quat};
use bevy_reflect::Reflect;

const QUAKE_ROLL_PITCH_YAW: EulerRot = EulerRot::XYZEx;

impl From<QAngles> for Quat {
    fn from(angles: QAngles) -> Quat {
        // See https://github.com/id-Software/Quake/blob/master/WinQuake/r_alias.c#L364-L369,
        // pitch (rotation around `right`) is inverted, but yaw and roll are not.
        Quat::from_euler(
            QUAKE_ROLL_PITCH_YAW,
            angles.roll_deg.to_radians(),
            -angles.pitch_deg.to_radians(),
            angles.yaw_deg.to_radians(),
        )
    }
}

impl From<QAngles> for Mat3 {
    fn from(angles: QAngles) -> Mat3 {
        Mat3::from_quat(angles.into())
    }
}

impl From<Quat> for QAngles {
    fn from(angles: Quat) -> QAngles {
        let (roll_rad, pitch_rad, yaw_rad) = angles.to_euler(QUAKE_ROLL_PITCH_YAW);

        QAngles {
            pitch_deg: -pitch_rad.to_degrees(),
            // TODO: Unclear if this is correct, we might need to invert it.
            roll_deg: roll_rad.to_degrees(),
            yaw_deg: yaw_rad.to_degrees(),
        }
    }
}

#[derive(Default, Reflect, Copy, Clone, PartialEq, Debug)]
pub struct QAngles {
    pub pitch_deg: f32,
    pub yaw_deg: f32,
    pub roll_deg: f32,
}

impl QAngles {
    pub fn to_array(&self) -> [f32; 3] {
        [self.pitch_deg, self.yaw_deg, self.roll_deg]
    }
}

impl From<[f32; 3]> for QAngles {
    fn from([pitch_deg, yaw_deg, roll_deg]: [f32; 3]) -> Self {
        Self { pitch_deg, yaw_deg, roll_deg }
    }
}

impl Mul<f32> for QAngles {
    type Output = Self;

    fn mul(self, rhs: f32) -> Self::Output {
        Self {
            pitch_deg: self.pitch_deg * rhs,
            roll_deg: self.roll_deg * rhs,
            yaw_deg: self.yaw_deg * rhs,
        }
    }
}

impl Add for QAngles {
    type Output = Self;

    fn add(self, rhs: Self) -> Self::Output {
        Self {
            pitch_deg: self.pitch_deg + rhs.pitch_deg,
            roll_deg: self.roll_deg + rhs.roll_deg,
            yaw_deg: self.yaw_deg + rhs.yaw_deg,
        }
    }
}

/// Quantizes an angle in degrees to Quake's 16-bit precision, wrapped into `[0, 360)`.
///
/// Equivalent to Quake's `anglemod`.
// TODO: Copied from Quake 1 source, can be done better.
pub fn angle_mod(quake_angle: f32) -> f32 {
    const PRECISION: f32 = 65536.;
    let quake_angle = quake_angle.rem_euclid(360.);

    (360f32 / PRECISION) * (quake_angle * PRECISION / 360.0).floor()
}

impl QAngles {
    /// Quantize the precision of each field to 16 bits.
    pub fn quantize(&self) -> Self {
        Self {
            pitch_deg: angle_mod(self.pitch_deg),
            roll_deg: angle_mod(self.roll_deg),
            yaw_deg: angle_mod(self.yaw_deg),
        }
    }
}
