//! Planes and the intersections of traces with them, for collision against BSP hulls.

use std::ops::Neg;

use bevy::prelude::*;
use num_derive::FromPrimitive;

#[derive(Copy, Clone, Debug, PartialEq)]
pub enum HyperplaneSide {
    Positive = 0,
    Negative = 1,
}

impl Neg for HyperplaneSide {
    type Output = HyperplaneSide;

    fn neg(self) -> Self::Output {
        match self {
            HyperplaneSide::Positive => HyperplaneSide::Negative,
            HyperplaneSide::Negative => HyperplaneSide::Positive,
        }
    }
}

impl HyperplaneSide {
    // TODO: check this against the original game logic.
    pub fn from_dist(dist: f32) -> HyperplaneSide {
        if dist >= 0.0 { HyperplaneSide::Positive } else { HyperplaneSide::Negative }
    }
}

#[derive(Debug)]
/// The intersection of a line or segment and a plane at a point.
pub struct PointIntersection {
    // percentage of distance between start and end where crossover occurred
    ratio: f32,

    // like `ratio`, but relative to the segment being tested rather than the whole trace
    relative_ratio: f32,

    // crossover point
    point: Vec3,

    // plane crossed over
    plane: Hyperplane,
}

impl PointIntersection {
    pub fn ratio(&self) -> f32 {
        self.ratio
    }

    /// The fraction of the tested segment (rather than the whole trace) at which the crossing
    /// occurred.
    pub fn relative_ratio(&self) -> f32 {
        self.relative_ratio
    }

    pub fn point(&self) -> Vec3 {
        self.point
    }

    pub fn plane(&self) -> &Hyperplane {
        &self.plane
    }
}

/// The intersection of a line or line segment with a plane.
///
/// A true mathematical representation would account for lines or segments contained entirely within
/// the plane, but here a distance of 0.0 is considered Positive. Thus, lines or segments contained
/// by the plane are considered to be `NoIntersection(Positive)`.
#[derive(Debug)]
pub enum LinePlaneIntersect {
    /// The line or line segment never intersects with the plane.
    NoIntersection(HyperplaneSide),

    /// The line or line segment intersects with the plane at precisely one point.
    PointIntersection(PointIntersection),
}

#[derive(Copy, Clone, Debug, FromPrimitive)]
pub enum Axis {
    X = 0,
    Y = 1,
    Z = 2,
}

#[derive(Copy, Clone, Debug)]
enum Alignment {
    Axis(Axis),
    Normal(Vec3),
}

#[derive(Copy, Clone, Debug)]
pub struct Hyperplane {
    alignment: Alignment,
    dist: f32,
}

impl Neg for Hyperplane {
    type Output = Self;

    fn neg(self) -> Self::Output {
        let normal = match self.alignment {
            Alignment::Axis(a) => {
                let mut n = Vec3::ZERO;
                n[a as usize] = -1.0;
                n
            }
            Alignment::Normal(n) => -n,
        };

        Hyperplane::new(normal, -self.dist)
    }
}

/// How far a trace stops in front of a plane it hits, `DIST_EPSILON` in Quake.
///
/// See https://github.com/id-Software/Quake/blob/master/WinQuake/world.c#L525
const DIST_EPSILON: f32 = 0.03125;

impl Hyperplane {
    /// Creates a new hyperplane aligned along the given normal, `dist` units away from the origin.
    ///
    /// If the given normal is equivalent to one of the axis normals, the hyperplane will be
    /// optimized to only consider that axis when performing point comparisons.
    pub fn new(normal: Vec3, dist: f32) -> Hyperplane {
        match normal {
            n if n == Vec3::X => Self::axis_x(dist),
            n if n == Vec3::Y => Self::axis_y(dist),
            n if n == Vec3::Z => Self::axis_z(dist),
            _ => Self::from_normal(normal, dist),
        }
    }

    /// Creates a new hyperplane aligned along the x-axis, `dist` units away from the origin.
    ///
    /// This hyperplane will only consider the x-axis when performing point comparisons.
    pub const fn axis_x(dist: f32) -> Hyperplane {
        Hyperplane { alignment: Alignment::Axis(Axis::X), dist }
    }

    /// Creates a new hyperplane aligned along the y-axis, `dist` units away from the origin.
    ///
    /// This hyperplane will only consider the y-axis when performing point comparisons.
    pub const fn axis_y(dist: f32) -> Hyperplane {
        Hyperplane { alignment: Alignment::Axis(Axis::Y), dist }
    }

    /// Creates a new hyperplane aligned along the z-axis, `dist` units away from the origin.
    ///
    /// This hyperplane will only consider the z-axis when performing point comparisons.
    pub const fn axis_z(dist: f32) -> Hyperplane {
        Hyperplane { alignment: Alignment::Axis(Axis::Z), dist }
    }

    /// Creates a new hyperplane aligned along the given normal, `dist` units away from the origin.
    ///
    /// This function will force the hyperplane alignment to be represented as a normal even if it
    /// is aligned along an axis.
    pub fn from_normal(normal: Vec3, dist: f32) -> Hyperplane {
        Hyperplane { alignment: Alignment::Normal(normal.normalize()), dist }
    }

    pub fn is_floor(&self) -> bool {
        // TODO: Magic number
        self.normal().z < -0.7
    }

    /// Returns the distance of this plane from the origin, along its normal.
    pub fn dist(&self) -> f32 {
        self.dist
    }

    /// Returns the surface normal of this plane.
    pub fn normal(&self) -> Vec3 {
        match self.alignment {
            Alignment::Axis(ax) => match ax {
                Axis::X => Vec3::X,
                Axis::Y => Vec3::Y,
                Axis::Z => Vec3::Z,
            },
            Alignment::Normal(normal) => normal,
        }
    }

    /// Calculates the shortest distance between this hyperplane and the given point.
    pub fn point_dist(&self, point: Vec3) -> f32 {
        match self.alignment {
            Alignment::Axis(a) => point[a as usize] - self.dist,
            Alignment::Normal(n) => point.dot(n) - self.dist,
        }
    }

    /// Calculates which side of this hyperplane the given point belongs to.
    ///
    /// Points with a distance of 0.0 are considered to be on the positive side.
    pub fn point_side(&self, point: Vec3) -> HyperplaneSide {
        match self.point_dist(point) {
            0f32.. => HyperplaneSide::Positive,
            _ => HyperplaneSide::Negative,
        }
    }

    /// Calculates the intersection of a line segment with this hyperplane.
    pub fn line_segment_intersection(
        &self,
        start: Vec3,
        end: Vec3,
        start_ratio: f32,
        end_ratio: f32,
    ) -> LinePlaneIntersect {
        let start_dist = self.point_dist(start);
        let end_dist = self.point_dist(end);

        debug!(
            "line_segment_intersection: alignment={:?} plane_dist={} start_dist={} end_dist={}",
            self.alignment, self.dist, start_dist, end_dist
        );

        let start_side = HyperplaneSide::from_dist(start_dist);
        let end_side = HyperplaneSide::from_dist(end_dist);

        // if both points fall on the same side of the hyperplane, there is no intersection
        if start_side == end_side {
            return LinePlaneIntersect::NoIntersection(start_side);
        }

        // Stop short of the plane, on the start side. Only the numerator is adjusted, so the hit
        // is `DIST_EPSILON` units in front of the plane (as in `SV_RecursiveHullCheck`).
        let backed_off_dist = start_dist - start_dist.signum() * DIST_EPSILON;
        let relative_ratio = (backed_off_dist / (start_dist - end_dist)).clamp(0., 1.);

        // calculate how far along the segment the intersection occurred
        let absolute_ratio = start_ratio.lerp(end_ratio, relative_ratio);

        let point = start.lerp(end, relative_ratio);

        let plane = match start_side {
            HyperplaneSide::Positive => self.to_owned(),
            HyperplaneSide::Negative => -self.to_owned(),
        };

        LinePlaneIntersect::PointIntersection(PointIntersection {
            ratio: absolute_ratio,
            relative_ratio,
            point,
            plane,
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const SLOP_FACTOR: f32 = 0.001;

    fn assert_approx_eq(a: f32, b: f32) {
        assert!((a - b).abs() < SLOP_FACTOR, "{a} != {b}");
    }

    fn assert_approx_eq_v3(a: Vec3, b: Vec3) {
        assert!((a - b).length() < SLOP_FACTOR, "{a} != {b}");
    }

    #[test]
    fn test_hyperplane_side_x() {
        let plane = Hyperplane::axis_x(1.);
        assert_eq!(plane.point_side(Vec3::X * 2.), HyperplaneSide::Positive);
        assert_eq!(plane.point_side(Vec3::X * -2.), HyperplaneSide::Negative);
    }

    #[test]
    fn test_hyperplane_side_y() {
        let plane = Hyperplane::axis_y(1.);
        assert_eq!(plane.point_side(Vec3::Y * 2.), HyperplaneSide::Positive);
        assert_eq!(plane.point_side(Vec3::Y * -2.), HyperplaneSide::Negative);
    }

    #[test]
    fn test_hyperplane_side_z() {
        let plane = Hyperplane::axis_z(1.);
        assert_eq!(plane.point_side(Vec3::Z * 2.), HyperplaneSide::Positive);
        assert_eq!(plane.point_side(Vec3::Z * -2.), HyperplaneSide::Negative);
    }

    #[test]
    fn test_hyperplane_side_arbitrary() {
        // test 16 hyperplanes around the origin
        for x_comp in [1., -1.].into_iter() {
            for y_comp in [1., -1.].into_iter() {
                for z_comp in [1., -1.].into_iter() {
                    for dist in [1, -1].into_iter() {
                        let base_vector = Vec3::new(x_comp, y_comp, z_comp);
                        let plane = Hyperplane::new(base_vector, dist as f32);
                        assert_eq!(
                            plane.point_side(Vec3::ZERO),
                            match dist {
                                1 => HyperplaneSide::Negative,
                                -1 => HyperplaneSide::Positive,
                                _ => unreachable!(),
                            }
                        );
                        assert_eq!(
                            plane.point_side(base_vector * 2. * dist as f32),
                            match dist {
                                1 => HyperplaneSide::Positive,
                                -1 => HyperplaneSide::Negative,
                                _ => unreachable!(),
                            }
                        );
                    }
                }
            }
        }
    }

    #[test]
    fn test_hyperplane_point_dist_x() {
        let plane = Hyperplane::axis_x(1.);
        assert_eq!(plane.point_dist(Vec3::X * 2.), 1.);
        assert_eq!(plane.point_dist(Vec3::ZERO), -1.);
    }

    #[test]
    fn test_hyperplane_point_dist_y() {
        let plane = Hyperplane::axis_y(1.);
        assert_eq!(plane.point_dist(Vec3::Y * 2.), 1.);
        assert_eq!(plane.point_dist(Vec3::ZERO), -1.);
    }

    #[test]
    fn test_hyperplane_point_dist_z() {
        let plane = Hyperplane::axis_z(1.);
        assert_eq!(plane.point_dist(Vec3::Z * 2.), 1.);
        assert_eq!(plane.point_dist(Vec3::ZERO), -1.);
    }

    #[test]
    fn test_hyperplane_point_dist_x_no_axis() {
        let plane = Hyperplane::from_normal(Vec3::X, 1.);
        assert_eq!(plane.point_dist(Vec3::X * 2.), 1.);
        assert_eq!(plane.point_dist(Vec3::ZERO), -1.);
    }

    #[test]
    fn test_hyperplane_point_dist_y_no_axis() {
        let plane = Hyperplane::from_normal(Vec3::Y, 1.);
        assert_eq!(plane.point_dist(Vec3::Y * 2.), 1.);
        assert_eq!(plane.point_dist(Vec3::ZERO), -1.);
    }

    #[test]
    fn test_hyperplane_point_dist_z_no_axis() {
        let plane = Hyperplane::from_normal(Vec3::Z, 1.);
        assert_eq!(plane.point_dist(Vec3::Z * 2.), 1.);
        assert_eq!(plane.point_dist(Vec3::ZERO), -1.);
    }

    #[test]
    fn test_hyperplane_line_segment_intersection_x() {
        let plane = Hyperplane::axis_x(1.);
        let start = Vec3::new(0., 0.5, 0.5);
        let end = Vec3::new(2., 0.5, 0.5);

        match plane.line_segment_intersection(start, end, 0., 1.) {
            LinePlaneIntersect::PointIntersection(p_i) => {
                // The hit is backed off from the plane by `DIST_EPSILON`, as in Quake.
                assert_approx_eq(p_i.ratio(), (1. - DIST_EPSILON) / 2.);
                assert_approx_eq_v3(p_i.point(), Vec3::new(1. - DIST_EPSILON, 0.5, 0.5));
            }
            _ => panic!(),
        }
    }

    #[test]
    fn test_hyperplane_line_segment_intersection_y() {
        let plane = Hyperplane::axis_y(1.);
        let start = Vec3::new(0.5, 0., 0.5);
        let end = Vec3::new(0.5, 2., 0.5);

        match plane.line_segment_intersection(start, end, 0., 1.) {
            LinePlaneIntersect::PointIntersection(p_i) => {
                // The hit is backed off from the plane by `DIST_EPSILON`, as in Quake.
                assert_approx_eq(p_i.ratio(), (1. - DIST_EPSILON) / 2.);
                assert_approx_eq_v3(p_i.point(), Vec3::new(0.5, 1. - DIST_EPSILON, 0.5));
            }
            _ => panic!(),
        }
    }

    #[test]
    fn test_hyperplane_line_segment_intersection_z() {
        let plane = Hyperplane::axis_z(1.);
        let start = Vec3::new(0.5, 0.5, 0.);
        let end = Vec3::new(0.5, 0.5, 2.);

        match plane.line_segment_intersection(start, end, 0., 1.) {
            LinePlaneIntersect::PointIntersection(p_i) => {
                // The hit is backed off from the plane by `DIST_EPSILON`, as in Quake.
                assert_approx_eq(p_i.ratio(), (1. - DIST_EPSILON) / 2.);
                assert_approx_eq_v3(p_i.point(), Vec3::new(0.5, 0.5, 1. - DIST_EPSILON));
            }
            _ => panic!(),
        }
    }
}
