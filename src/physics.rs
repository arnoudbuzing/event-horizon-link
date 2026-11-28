//! Relativistic black hole physics: metric properties, exact Schwarzschild null
//! geodesic integration (RK4), and parallel gravitational-lensing raytracing.

use std::f64::consts::PI;

#[derive(Copy, Clone, Debug, Default)]
pub struct Vec3 {
    pub x: f64,
    pub y: f64,
    pub z: f64,
}

impl Vec3 {
    #[inline]
    pub const fn new(x: f64, y: f64, z: f64) -> Self {
        Self { x, y, z }
    }

    #[inline]
    pub fn add(self, o: Self) -> Self {
        Self::new(self.x + o.x, self.y + o.y, self.z + o.z)
    }

    #[inline]
    pub fn sub(self, o: Self) -> Self {
        Self::new(self.x - o.x, self.y - o.y, self.z - o.z)
    }

    #[inline]
    pub fn scale(self, s: f64) -> Self {
        Self::new(self.x * s, self.y * s, self.z * s)
    }

    #[inline]
    pub fn dot(self, o: Self) -> f64 {
        self.x * o.x + self.y * o.y + self.z * o.z
    }

    #[inline]
    pub fn cross(self, o: Self) -> Self {
        Self::new(
            self.y * o.z - self.z * o.y,
            self.z * o.x - self.x * o.z,
            self.x * o.y - self.y * o.x,
        )
    }

    #[inline]
    pub fn norm_sq(self) -> f64 {
        self.dot(self)
    }

    #[inline]
    pub fn norm(self) -> f64 {
        self.norm_sq().sqrt()
    }

    #[inline]
    pub fn normalize(self) -> Self {
        let n = self.norm();
        if n > 0.0 {
            self.scale(1.0 / n)
        } else {
            Self::default()
        }
    }
}

/// Core geometric-unit (G = c = 1) properties of a Kerr (or Schwarzschild when a = 0) black hole.
#[derive(Copy, Clone, Debug)]
pub struct BlackHoleProperties {
    pub mass: f64,
    pub spin: f64,
    pub outer_horizon: f64,
    pub inner_horizon: f64,
    pub equatorial_ergosphere: f64,
    pub prograde_photon_orbit: f64,
    pub retrograde_photon_orbit: f64,
    pub prograde_isco: f64,
    pub retrograde_isco: f64,
    pub critical_impact_parameter: f64,
}

/// Computes exact Kerr/Schwarzschild characteristic radii in geometric units (G = c = 1).
/// `spin` is the dimensionless spin parameter `a* = J / M^2` in `[-1, 1]`.
pub fn compute_black_hole_properties(mass: f64, spin_dimless: f64) -> Result<BlackHoleProperties, &'static str> {
    if !mass.is_finite() || mass <= 0.0 {
        return Err("mass must be positive");
    }
    if !spin_dimless.is_finite() || spin_dimless.abs() > 1.0 {
        return Err("dimensionless spin must lie in [-1, 1]");
    }

    let a_star = spin_dimless.abs();
    let sqrt_term = (1.0 - a_star * a_star).max(0.0).sqrt();
    let outer_horizon = mass * (1.0 + sqrt_term);
    let inner_horizon = mass * (1.0 - sqrt_term);
    let equatorial_ergosphere = 2.0 * mass;

    // Bardeen-Press-Teukolsky (1972) equatorial photon orbits
    let prograde_photon_orbit =
        2.0 * mass * (1.0 + ((2.0 / 3.0) * (-a_star).acos()).cos());
    let retrograde_photon_orbit =
        2.0 * mass * (1.0 + ((2.0 / 3.0) * (a_star).acos()).cos());

    // Bardeen-Press-Teukolsky (1972) equatorial ISCO radii
    let z1 = 1.0
        + (1.0 - a_star * a_star).cbrt()
            * ((1.0 + a_star).cbrt() + (1.0 - a_star).cbrt());
    let z2 = (3.0 * a_star * a_star + z1 * z1).sqrt();
    let isco_rad = ((3.0 - z1) * (3.0 + z1 + 2.0 * z2)).max(0.0).sqrt();
    let prograde_isco = mass * (3.0 + z2 - isco_rad);
    let retrograde_isco = mass * (3.0 + z2 + isco_rad);

    // Schwarzschild shadow critical impact parameter 3*sqrt(3)*M
    let critical_impact_parameter = 3.0 * 3.0_f64.sqrt() * mass;

    Ok(BlackHoleProperties {
        mass,
        spin: spin_dimless * mass,
        outer_horizon,
        inner_horizon,
        equatorial_ergosphere,
        prograde_photon_orbit,
        retrograde_photon_orbit,
        prograde_isco,
        retrograde_isco,
        critical_impact_parameter,
    })
}

/// Evaluates equatorial circular geodesic `(metric_norm, energy)` for a Kerr-Newman black hole
/// at Boyer-Lindquist radius `r`, with `sign = +1.0` (prograde) or `-1.0` (retrograde).
fn kerr_newman_circular_norm_energy(r: f64, mass: f64, abs_a: f64, q: f64, sign: f64) -> Option<(f64, f64)> {
    let mrq = mass * r - q * q;
    if mrq <= 0.0 || r <= 0.0 {
        return None;
    }
    let upsilon = mrq.sqrt();
    let r2 = r * r;
    let a2 = abs_a * abs_a;
    let two_mr_q2 = 2.0 * mass * r - q * q;
    let denom_om = r2 + sign * abs_a * upsilon;
    if denom_om.abs() < 1e-12 {
        return None;
    }
    let omega = (sign * upsilon) / denom_om;
    let g_tt = -(1.0 - two_mr_q2 / r2);
    let g_tphi = -abs_a * two_mr_q2 / r2;
    let g_phiphi = r2 + a2 + (a2 * two_mr_q2) / r2;
    let norm = -g_tt - 2.0 * g_tphi * omega - g_phiphi * omega * omega;
    let energy = if norm > 1e-14 {
        (-g_tt - g_tphi * omega) / norm.sqrt()
    } else {
        f64::INFINITY
    };
    Some((norm, energy))
}

fn find_kn_photon_orbit(mass: f64, abs_a: f64, q: f64, r_plus: f64, sign: f64) -> f64 {
    let mut lo = (r_plus + 1e-6 * mass).max((q * q / mass) * 1.0001);
    let mut hi = 6.0 * mass;
    if kerr_newman_circular_norm_energy(lo, mass, abs_a, q, sign)
        .map(|(n, _)| n >= 0.0)
        .unwrap_or(false)
    {
        return r_plus;
    }
    for _ in 0..80 {
        let mid = 0.5 * (lo + hi);
        let norm = kerr_newman_circular_norm_energy(mid, mass, abs_a, q, sign)
            .map(|(n, _)| n)
            .unwrap_or(-1.0);
        if norm < 0.0 {
            lo = mid;
        } else {
            hi = mid;
        }
    }
    0.5 * (lo + hi)
}

fn find_kn_isco(mass: f64, abs_a: f64, q: f64, r_ph: f64, sign: f64) -> f64 {
    let mut a = r_ph + 1e-4 * mass;
    let mut b = 22.0 * mass;
    let phi = 0.5 * (5.0_f64.sqrt() - 1.0);
    let eval = |r: f64| -> f64 {
        kerr_newman_circular_norm_energy(r, mass, abs_a, q, sign)
            .map(|(_, e)| e)
            .unwrap_or(1e9)
    };
    let mut c = b - phi * (b - a);
    let mut d = a + phi * (b - a);
    let mut fc = eval(c);
    let mut fd = eval(d);
    for _ in 0..90 {
        if fc < fd {
            b = d;
            d = c;
            fd = fc;
            c = b - phi * (b - a);
            fc = eval(c);
        } else {
            a = c;
            c = d;
            fc = fd;
            d = a + phi * (b - a);
            fd = eval(d);
        }
    }
    0.5 * (a + b)
}

/// Computes exact Kerr-Newman characteristic radii in geometric units (G = c = 1)
/// for dimensionless spin `spin_dimless` and dimensionless electric charge `charge_dimless`
/// satisfying `spin_dimless^2 + charge_dimless^2 <= 1`.
pub fn compute_kerr_newman_properties(
    mass: f64,
    spin_dimless: f64,
    charge_dimless: f64,
) -> Result<BlackHoleProperties, &'static str> {
    if charge_dimless == 0.0 {
        return compute_black_hole_properties(mass, spin_dimless);
    }
    if !mass.is_finite() || mass <= 0.0 {
        return Err("mass must be positive");
    }
    if !spin_dimless.is_finite()
        || !charge_dimless.is_finite()
        || spin_dimless * spin_dimless + charge_dimless * charge_dimless > 1.0 + 1e-12
    {
        return Err("spin^2 + charge^2 must not exceed 1");
    }

    let a_star = spin_dimless.abs();
    let abs_a = a_star * mass;
    let q = charge_dimless * mass;
    let q_star = charge_dimless;
    let disc = (1.0 - a_star * a_star - q_star * q_star).max(0.0).sqrt();
    let outer_horizon = mass * (1.0 + disc);
    let inner_horizon = mass * (1.0 - disc);
    let equatorial_ergosphere = mass * (1.0 + (1.0 - q_star * q_star).max(0.0).sqrt());

    let prograde_photon_orbit = find_kn_photon_orbit(mass, abs_a, q, outer_horizon, 1.0);
    let retrograde_photon_orbit = find_kn_photon_orbit(mass, abs_a, q, outer_horizon, -1.0);
    let prograde_isco = find_kn_isco(mass, abs_a, q, prograde_photon_orbit, 1.0);
    let retrograde_isco = find_kn_isco(mass, abs_a, q, retrograde_photon_orbit, -1.0);

    // Critical impact parameter from photon orbit (exact b_crit = r_ph^2 / sqrt(Delta(r_ph)) when a = 0)
    let delta_ph = (prograde_photon_orbit * prograde_photon_orbit - 2.0 * mass * prograde_photon_orbit + abs_a * abs_a + q * q)
        .max(1e-9);
    let critical_impact_parameter = if abs_a < 1e-8 * mass {
        prograde_photon_orbit * prograde_photon_orbit / delta_ph.sqrt()
    } else {
        let b_pro = prograde_photon_orbit * prograde_photon_orbit / delta_ph.sqrt();
        let delta_ret = (retrograde_photon_orbit * retrograde_photon_orbit - 2.0 * mass * retrograde_photon_orbit + abs_a * abs_a + q * q)
            .max(1e-9);
        let b_ret = retrograde_photon_orbit * retrograde_photon_orbit / delta_ret.sqrt();
        0.5 * (b_pro + b_ret)
    };

    Ok(BlackHoleProperties {
        mass,
        spin: spin_dimless * mass,
        outer_horizon,
        inner_horizon,
        equatorial_ergosphere,
        prograde_photon_orbit,
        retrograde_photon_orbit,
        prograde_isco,
        retrograde_isco,
        critical_impact_parameter,
    })
}

/// Exact Schwarzschild null geodesic acceleration in 3D Cartesian coordinates:
///   d^2 r / d lambda^2 = -3 * M * h^2 * r / |r|^5
/// where h^2 = |r x v|^2 is a constant of motion.
#[inline]
fn geodesic_accel(pos: Vec3, mass: f64, h_sq: f64) -> Vec3 {
    let r2 = pos.norm_sq();
    let r5 = r2 * r2 * r2.sqrt();
    pos.scale(-3.0 * mass * h_sq / r5)
}

#[inline]
fn rk4_step(pos: Vec3, vel: Vec3, mass: f64, h_sq: f64, dt: f64) -> (Vec3, Vec3) {
    let k1_p = vel;
    let k1_v = geodesic_accel(pos, mass, h_sq);

    let p2 = pos.add(k1_p.scale(0.5 * dt));
    let v2 = vel.add(k1_v.scale(0.5 * dt));
    let k2_p = v2;
    let k2_v = geodesic_accel(p2, mass, h_sq);

    let p3 = pos.add(k2_p.scale(0.5 * dt));
    let v3 = vel.add(k2_v.scale(0.5 * dt));
    let k3_p = v3;
    let k3_v = geodesic_accel(p3, mass, h_sq);

    let p4 = pos.add(k3_p.scale(dt));
    let v4 = vel.add(k3_v.scale(dt));
    let k4_p = v4;
    let k4_v = geodesic_accel(p4, mass, h_sq);

    let next_pos = pos.add(
        k1_p.add(k2_p.scale(2.0))
            .add(k3_p.scale(2.0))
            .add(k4_p)
            .scale(dt / 6.0),
    );
    let next_vel = vel.add(
        k1_v.add(k2_v.scale(2.0))
            .add(k3_v.scale(2.0))
            .add(k4_v)
            .scale(dt / 6.0),
    );
    (next_pos, next_vel)
}

/// Integrates a 2D equatorial null geodesic in a Schwarzschild spacetime of mass `mass`.
/// Ray starts at `(-start_x, impact_param)` moving in the `+x` direction.
/// Returns a flat Vec of `[x0, y0, x1, y1, ...]` coordinates.
pub fn trace_schwarzschild_geodesic(
    mass: f64,
    impact_param: f64,
    start_x: f64,
    max_steps: usize,
    base_step: f64,
) -> Vec<f64> {
    let r_horizon = 2.0 * mass;
    let r_escape = (start_x * start_x + impact_param * impact_param).sqrt().max(20.0 * mass) * 1.15;

    let mut pos = Vec3::new(-start_x.abs(), impact_param, 0.0);
    let mut vel = Vec3::new(1.0, 0.0, 0.0);
    let h_sq = pos.cross(vel).norm_sq();

    let mut points = Vec::with_capacity((max_steps.min(4096) + 1) * 2);
    points.push(pos.x);
    points.push(pos.y);

    for _ in 0..max_steps {
        let r = pos.norm();
        if r <= r_horizon * 1.01 {
            break;
        }
        if r > r_escape && pos.dot(vel) > 0.0 {
            break;
        }
        // Adaptive step size: smaller near the photon sphere/horizon, larger far away
        let dt = base_step * (r / (6.0 * mass)).clamp(0.08, 3.0);
        let (next_pos, next_vel) = rk4_step(pos, vel, mass, h_sq, dt);
        pos = next_pos;
        vel = next_vel;
        points.push(pos.x);
        points.push(pos.y);
    }

    points
}

/// Exact Schwarzschild timelike (massive-particle) geodesic acceleration in 3D Cartesian
/// coordinates with proper time `tau`:
///   d^2 r / d tau^2 = -M * r / r^3 - 3 * M * h^2 * r / r^5
/// where h^2 = |r x v|^2 is a conserved specific angular momentum squared.
#[inline]
fn massive_accel(pos: Vec3, mass: f64, h_sq: f64) -> Vec3 {
    let r2 = pos.norm_sq();
    let r = r2.sqrt();
    let r3 = r2 * r;
    let r5 = r3 * r2;
    pos.scale(-mass / r3 - 3.0 * mass * h_sq / r5)
}

#[inline]
fn massive_rk4_step(pos: Vec3, vel: Vec3, mass: f64, h_sq: f64, dt: f64) -> (Vec3, Vec3) {
    let k1_p = vel;
    let k1_v = massive_accel(pos, mass, h_sq);

    let p2 = pos.add(k1_p.scale(0.5 * dt));
    let v2 = vel.add(k1_v.scale(0.5 * dt));
    let k2_p = v2;
    let k2_v = massive_accel(p2, mass, h_sq);

    let p3 = pos.add(k2_p.scale(0.5 * dt));
    let v3 = vel.add(k2_v.scale(0.5 * dt));
    let k3_p = v3;
    let k3_v = massive_accel(p3, mass, h_sq);

    let p4 = pos.add(k3_p.scale(dt));
    let v4 = vel.add(k3_v.scale(dt));
    let k4_p = v4;
    let k4_v = massive_accel(p4, mass, h_sq);

    let next_pos = pos.add(
        k1_p.add(k2_p.scale(2.0))
            .add(k3_p.scale(2.0))
            .add(k4_p)
            .scale(dt / 6.0),
    );
    let next_vel = vel.add(
        k1_v.add(k2_v.scale(2.0))
            .add(k3_v.scale(2.0))
            .add(k4_v)
            .scale(dt / 6.0),
    );
    (next_pos, next_vel)
}

/// Integrates a 2D equatorial Schwarzschild timelike (massive-particle) orbit.
/// Starts at `(r0, 0)` with initial proper-time velocity `(v_r0, v_phi0)`.
/// Reproduces perihelion precession, zoom-whirl orbits, circular orbits, and plunges.
pub fn trace_massive_orbit(
    mass: f64,
    r0: f64,
    v_r0: f64,
    v_phi0: f64,
    max_steps: usize,
    base_step: f64,
) -> Vec<f64> {
    let r_horizon = 2.0 * mass;
    let r_escape = (r0.abs() * 6.0).max(120.0 * mass);

    let mut pos = Vec3::new(r0, 0.0, 0.0);
    let mut vel = Vec3::new(v_r0, v_phi0, 0.0);
    let h_sq = pos.cross(vel).norm_sq();

    let mut points = Vec::with_capacity((max_steps.min(8192) + 1) * 2);
    points.push(pos.x);
    points.push(pos.y);

    for _ in 0..max_steps {
        let r = pos.norm();
        if r <= r_horizon * 1.015 {
            break;
        }
        if r > r_escape && pos.dot(vel) > 0.0 {
            break;
        }
        let dt = base_step * (r / (8.0 * mass)).clamp(0.12, 2.5);
        let (next_pos, next_vel) = massive_rk4_step(pos, vel, mass, h_sq, dt);
        pos = next_pos;
        vel = next_vel;
        points.push(pos.x);
        points.push(pos.y);
    }

    points
}

/// Simple deterministic hash for procedural background stars.
#[inline]
fn hash_u64(mut x: u64) -> u64 {
    x ^= x >> 33;
    x = x.wrapping_mul(0xff51afd7ed558ccd);
    x ^= x >> 33;
    x = x.wrapping_mul(0xc4ceb9fe1a85ec53);
    x ^= x >> 33;
    x
}

/// Evaluates a subtle procedural deep-space starfield for an escaped ray direction.
fn sample_starfield(dir: Vec3) -> [f64; 3] {
    let d = dir.normalize();
    let theta = d.y.clamp(-1.0, 1.0).acos(); // [0, pi]
    let phi = d.z.atan2(d.x) + PI; // [0, 2pi]

    // Subtle galactic dust band
    let band = (-((d.y * 0.85 + d.x * 0.35).powi(2)) * 18.0).exp();
    let mut r = 0.008 + 0.016 * band;
    let mut g = 0.010 + 0.020 * band;
    let mut b = 0.018 + 0.036 * band;

    // Grid-based crisp stars
    let n_theta = 180.0;
    let n_phi = 360.0;
    let it = (theta / PI * n_theta).floor() as i64;
    let ip = (phi / (2.0 * PI) * n_phi).floor() as i64;
    let ft = (theta / PI * n_theta) - it as f64 - 0.5;
    let fp = (phi / (2.0 * PI) * n_phi) - ip as f64 - 0.5;

    let h = hash_u64(((it as u64).wrapping_mul(73856093)) ^ ((ip as u64).wrapping_mul(19349663)));
    if (h & 0xFF) < 6 {
        let jx = (((h >> 8) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let jy = (((h >> 16) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let dist2 = (ft - jx).powi(2) + (fp - jy).powi(2);
        let intensity = (-dist2 * 45.0).exp() * (0.45 + 0.55 * (((h >> 24) & 0xFF) as f64 / 255.0));
        let tint = ((h >> 32) & 0xFF) as f64 / 255.0;
        r += intensity * (0.85 + 0.15 * tint);
        g += intensity * 0.92;
        b += intensity * (1.0 - 0.2 * tint);
    }

    [r, g, b]
}

/// Maps relativistic disk temperature / Doppler-boosted intensity to warm blackbody RGB.
fn blackbody_rgb(temp_norm: f64, brightness: f64) -> [f64; 3] {
    let t = temp_norm.clamp(0.0, 1.5);
    // Warm orange-red at low T -> golden-white -> blue-white at high T
    let r = (1.15 * t.powf(0.55)).clamp(0.0, 1.3);
    let g = (0.95 * t.powf(1.15)).clamp(0.0, 1.2);
    let b = (0.85 * t.powf(2.10)).clamp(0.0, 1.15);
    [r * brightness, g * brightness, b * brightness]
}

/// ACES-inspired filmic tone mapping from HDR linear RGB to display `[0, 1]`.
#[inline]
fn tonemap(x: f64) -> f64 {
    let a = 2.51;
    let b = 0.03;
    let c = 2.43;
    let d = 0.59;
    let e = 0.14;
    let v = (x * (a * x + b)) / (x * (c * x + d) + e);
    v.clamp(0.0, 1.0).powf(1.0 / 2.2)
}

/// Optional equirectangular RGB background skybox (`height x width x 3` row-major, `[0, 1]`).
#[derive(Copy, Clone)]
pub struct BackgroundTexture<'a> {
    pub width: usize,
    pub height: usize,
    pub data: &'a [f64],
}

impl<'a> BackgroundTexture<'a> {
    /// Bilinearly samples the equirectangular skybox at spherical coordinates
    /// `theta` in `[0, pi]` (0 = north pole, pi = south pole) and `phi` in radians,
    /// where `phi = pi` maps to horizontal center `u = 0.5`.
    /// Converts sRGB `[0, 1]` to linear HDR space so ACES tonemapping preserves colors.
    pub fn sample_equirectangular(&self, theta: f64, phi: f64) -> [f64; 3] {
        let u = (phi / (2.0 * PI)).rem_euclid(1.0);
        let v = (theta / PI).clamp(0.0, 1.0);

        let fx = u * (self.width as f64) - 0.5;
        let fy = v * ((self.height.saturating_sub(1)) as f64);

        let x0 = fx.floor() as isize;
        let y0 = fy.floor() as isize;
        let tx = fx - x0 as f64;
        let ty = fy - y0 as f64;

        let w = self.width as isize;
        let h = self.height as isize;
        let ix0 = x0.rem_euclid(w) as usize;
        let ix1 = (x0 + 1).rem_euclid(w) as usize;
        let iy0 = y0.clamp(0, h - 1) as usize;
        let iy1 = (y0 + 1).clamp(0, h - 1) as usize;

        let p00 = (iy0 * self.width + ix0) * 3;
        let p10 = (iy0 * self.width + ix1) * 3;
        let p01 = (iy1 * self.width + ix0) * 3;
        let p11 = (iy1 * self.width + ix1) * 3;

        let w00 = (1.0 - tx) * (1.0 - ty);
        let w10 = tx * (1.0 - ty);
        let w01 = (1.0 - tx) * ty;
        let w11 = tx * ty;

        let mut out = [0.0_f64; 3];
        for c in 0..3 {
            let srgb = (w00 * self.data[p00 + c]
                + w10 * self.data[p10 + c]
                + w01 * self.data[p01 + c]
                + w11 * self.data[p11 + c])
                .clamp(0.0, 1.0);
            // Convert sRGB to linear light for compositing + ACES tonemapping
            out[c] = srgb.powf(2.2) * 1.15;
        }
        out
    }
}

/// Parameters for the Schwarzschild black hole raytracer.
#[derive(Copy, Clone, Debug)]
pub struct RenderParams {
    pub width: usize,
    pub height: usize,
    pub mass: f64,
    pub camera_distance: f64,
    pub inclination_deg: f64,
    pub disk_inner: f64,
    pub disk_outer: f64,
    pub fov_deg: f64,
    pub show_disk: bool,
    pub disk_phase: f64,
    pub hotspot_intensity: f64,
}

/// Traces a single camera ray and returns tone-mapped `[R, G, B]` in `[0, 1]`.
fn trace_pixel_ray(
    cam_pos: Vec3,
    ray_dir: Vec3,
    p: &RenderParams,
    bg_tex: Option<BackgroundTexture<'_>>,
) -> [f64; 3] {
    let mass = p.mass;
    let r_horizon = 2.0 * mass;
    let r_escape = p.camera_distance.max(p.disk_outer) * 2.4;

    let mut pos = cam_pos;
    let mut vel = ray_dir.normalize();
    let h_sq = pos.cross(vel).norm_sq();

    let mut accum = [0.0_f64; 3];
    let mut transmittance = 1.0_f64;
    let mut captured = false;

    let max_steps = 420;
    for _ in 0..max_steps {
        let r = pos.norm();
        if r <= r_horizon * 1.015 {
            captured = true;
            break;
        }
        if r > r_escape && pos.dot(vel) > 0.0 {
            break;
        }

        // Adaptive step size: tight near the photon sphere (3M) and disk plane
        let near_plane = if p.show_disk {
            (pos.y.abs() / (1.5 * mass)).clamp(0.35, 1.0)
        } else {
            1.0
        };
        let dt = (0.075 * r * near_plane).clamp(0.04 * mass, 1.2 * mass);

        let (next_pos, next_vel) = rk4_step(pos, vel, mass, h_sq, dt);

        // Check equatorial plane (y = 0) crossing for thin accretion disk
        if p.show_disk && ((pos.y > 0.0 && next_pos.y <= 0.0) || (pos.y < 0.0 && next_pos.y >= 0.0)) {
            let frac = pos.y.abs() / (pos.y.abs() + next_pos.y.abs() + 1e-12);
            let hit = pos.add(next_pos.sub(pos).scale(frac));
            let r_hit = (hit.x * hit.x + hit.z * hit.z).sqrt();

            if r_hit >= p.disk_inner && r_hit <= p.disk_outer {
                let u = (r_hit - p.disk_inner) / (p.disk_outer - p.disk_inner);
                // Smooth inner/outer edge envelope + radial falloff
                let inner_fade = (u * 14.0).clamp(0.0, 1.0);
                let outer_fade = ((1.0 - u) * 3.0).clamp(0.0, 1.0);
                let radial = inner_fade * outer_fade * (p.disk_inner / r_hit).powf(1.65);

                // Subtle Keplerian spiral filaments (differentially rotated by disk_phase)
                let phi = hit.z.atan2(hit.x);
                let omega_k = (mass / (r_hit * r_hit * r_hit)).sqrt();
                let phi_rot = phi - omega_k * p.disk_phase;
                let rings = 0.78
                    + 0.14 * (r_hit * 2.6 + phi_rot * 2.0).sin()
                    + 0.08 * (r_hit * 5.8 - phi_rot * 3.0).cos();

                // Relativistic Doppler beaming (prograde Keplerian orbit in x-z plane)
                let v_orb = (mass / r_hit).sqrt().min(0.65);
                let tangent = Vec3::new(-hit.z / r_hit, 0.0, hit.x / r_hit);
                // Ray travels from camera to disk; approaching material moves opposite to ray_dir
                let cos_alpha = -vel.normalize().dot(tangent);
                let gamma = (1.0 - v_orb * v_orb).max(0.1).sqrt().recip();
                let doppler = (gamma * (1.0 - v_orb * cos_alpha)).recip();
                let grav_redshift = (1.0 - r_horizon / r_hit).max(0.05).sqrt();
                let g_factor = (doppler * grav_redshift).clamp(0.25, 2.6);

                let mut brightness = radial * rings * g_factor.powf(2.6) * 1.45;
                let mut temp_norm = (0.45 + 0.65 * (1.0 - u)) * g_factor.powf(0.75);

                // Optional orbiting relativistic plasma hot spot near the inner disk edge
                if p.hotspot_intensity > 0.0 {
                    let r_spot = p.disk_inner * 1.18;
                    let omega_spot = (mass / (r_spot * r_spot * r_spot)).sqrt();
                    let phi_spot = omega_spot * p.disk_phase;
                    let sx = r_spot * phi_spot.cos();
                    let sz = r_spot * phi_spot.sin();
                    let dx = hit.x - sx;
                    let dz = hit.z - sz;
                    let sigma = 0.22 * r_spot;
                    let blob = (-(dx * dx + dz * dz) / (2.0 * sigma * sigma)).exp();
                    let flare = p.hotspot_intensity * blob * g_factor.powf(3.0);
                    brightness += flare * 2.4;
                    temp_norm += flare * 0.65;
                }
                let rgb = blackbody_rgb(temp_norm, brightness);

                let alpha = (0.82 * inner_fade * outer_fade).clamp(0.0, 0.92);
                accum[0] += transmittance * rgb[0];
                accum[1] += transmittance * rgb[1];
                accum[2] += transmittance * rgb[2];
                transmittance *= 1.0 - alpha * 0.65;
                if transmittance < 0.02 {
                    break;
                }
            }
        }

        pos = next_pos;
        vel = next_vel;
    }

    if !captured && transmittance > 0.02 {
        let bg = match bg_tex {
            Some(tex) => {
                let d = vel.normalize();
                let theta = d.y.clamp(-1.0, 1.0).acos();
                // Map -z (straight behind black hole) to phi = pi (horizontal center u = 0.5)
                let phi = PI + d.x.atan2(-d.z);
                tex.sample_equirectangular(theta, phi)
            }
            None => sample_starfield(vel),
        };
        accum[0] += transmittance * bg[0];
        accum[1] += transmittance * bg[1];
        accum[2] += transmittance * bg[2];
    }

    [tonemap(accum[0]), tonemap(accum[1]), tonemap(accum[2])]
}

/// Renders a Schwarzschild black hole with a lensed relativistic accretion disk
/// and optional equirectangular background skybox.
/// Returns a flat `height * width * 3` RGB f64 buffer in row-major order (top to bottom).
pub fn render_black_hole_image(p: &RenderParams, bg_tex: Option<BackgroundTexture<'_>>) -> Vec<f64> {
    let w = p.width;
    let h = p.height;
    let mut buf = vec![0.0_f64; w * h * 3];

    let inc = p.inclination_deg.to_radians();
    let cam_pos = Vec3::new(0.0, p.camera_distance * inc.sin(), p.camera_distance * inc.cos());
    let forward = cam_pos.scale(-1.0).normalize();
    let world_up = Vec3::new(0.0, 1.0, 0.0);
    let right = forward.cross(world_up).normalize();
    let up = right.cross(forward).normalize();

    let aspect = w as f64 / h as f64;
    let tan_half_fov = (0.5 * p.fov_deg.to_radians()).tan();

    let n_threads = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(4)
        .min(h.max(1));
    let rows_per_chunk = (h + n_threads - 1) / n_threads;

    std::thread::scope(|scope| {
        for (chunk_idx, chunk) in buf.chunks_mut(rows_per_chunk * w * 3).enumerate() {
            let y_start = chunk_idx * rows_per_chunk;
            scope.spawn(move || {
                let chunk_rows = chunk.len() / (w * 3);
                for local_y in 0..chunk_rows {
                    let y = y_start + local_y;
                    let ndc_y = 1.0 - 2.0 * (y as f64 + 0.5) / h as f64;
                    let py = ndc_y * tan_half_fov;
                    for x in 0..w {
                        let ndc_x = 2.0 * (x as f64 + 0.5) / w as f64 - 1.0;
                        let px = ndc_x * aspect * tan_half_fov;
                        let ray_dir = forward
                            .add(right.scale(px))
                            .add(up.scale(py))
                            .normalize();
                        let rgb = trace_pixel_ray(cam_pos, ray_dir, p, bg_tex);
                        let off = (local_y * w + x) * 3;
                        chunk[off] = rgb[0];
                        chunk[off + 1] = rgb[1];
                        chunk[off + 2] = rgb[2];
                    }
                }
            });
        }
    });

    buf
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn schwarzschild_properties_exact() {
        let props = compute_black_hole_properties(1.0, 0.0).unwrap();
        assert!((props.outer_horizon - 2.0).abs() < 1e-12);
        assert!((props.inner_horizon - 0.0).abs() < 1e-12);
        assert!((props.prograde_photon_orbit - 3.0).abs() < 1e-12);
        assert!((props.prograde_isco - 6.0).abs() < 1e-12);
        assert!((props.critical_impact_parameter - 3.0 * 3.0_f64.sqrt()).abs() < 1e-12);
    }

    #[test]
    fn extremal_kerr_properties_exact() {
        let props = compute_black_hole_properties(1.0, 1.0).unwrap();
        assert!((props.outer_horizon - 1.0).abs() < 1e-12);
        assert!((props.prograde_photon_orbit - 1.0).abs() < 1e-6);
        assert!((props.prograde_isco - 1.0).abs() < 1e-6);
        assert!((props.retrograde_isco - 9.0).abs() < 1e-6);
    }

    #[test]
    fn geodesic_capture_vs_escape() {
        // b = 4.0 < 3*sqrt(3) ~ 5.196 -> captured at r ~ 2M
        let captured = trace_schwarzschild_geodesic(1.0, 4.0, 30.0, 2000, 0.2);
        let n = captured.len();
        let r_end = (captured[n - 2].powi(2) + captured[n - 1].powi(2)).sqrt();
        assert!(r_end < 2.2, "expected capture, got r_end={}", r_end);

        // b = 8.0 > 3*sqrt(3) -> escapes with negative y deflection
        let escaped = trace_schwarzschild_geodesic(1.0, 8.0, 30.0, 2000, 0.2);
        let m = escaped.len();
        let r_end_esc = (escaped[m - 2].powi(2) + escaped[m - 1].powi(2)).sqrt();
        assert!(r_end_esc > 25.0, "expected escape, got r_end={}", r_end_esc);
    }

    #[test]
    fn render_small_image_valid_rgb() {
        let params = RenderParams {
            width: 32,
            height: 24,
            mass: 1.0,
            camera_distance: 18.0,
            inclination_deg: 14.0,
            disk_inner: 6.0,
            disk_outer: 16.0,
            fov_deg: 45.0,
            show_disk: true,
            disk_phase: 0.0,
            hotspot_intensity: 0.0,
        };
        let buf = render_black_hole_image(&params, None);
        assert_eq!(buf.len(), 32 * 24 * 3);
        assert!(buf.iter().all(|&v| v.is_finite() && (0.0..=1.0).contains(&v)));
    }

    #[test]
    fn massive_circular_orbit_conserves_radius() {
        // Exact Schwarzschild circular orbit at r = 10M has v_phi = sqrt(M / (r - 3M)) = sqrt(1/7)
        let r0 = 10.0;
        let v_phi = (1.0_f64 / 7.0).sqrt();
        let pts = trace_massive_orbit(1.0, r0, 0.0, v_phi, 600, 0.2);
        let n = pts.len() / 2;
        assert!(n > 500);
        for i in 0..n {
            let r = (pts[2 * i].powi(2) + pts[2 * i + 1].powi(2)).sqrt();
            assert!((r - r0).abs() < 1e-3, "radius drifted to {} at step {}", r, i);
        }
    }

    #[test]
    fn background_texture_sampling_works() {
        let tex_data = vec![0.2, 0.5, 0.9].repeat(16 * 8);
        let tex = BackgroundTexture {
            width: 16,
            height: 8,
            data: &tex_data,
        };
        let params = RenderParams {
            width: 24,
            height: 16,
            mass: 1.0,
            camera_distance: 18.0,
            inclination_deg: 0.0,
            disk_inner: 6.0,
            disk_outer: 16.0,
            fov_deg: 45.0,
            show_disk: false,
            disk_phase: 0.0,
            hotspot_intensity: 0.0,
        };
        let buf = render_black_hole_image(&params, Some(tex));
        assert_eq!(buf.len(), 24 * 16 * 3);
        // Corner pixel should reflect blue-dominant skybox, center pixel should be black shadow
        assert!(buf[2] > buf[0], "expected blue > red on corner pixel");
        let center = (8 * 24 + 12) * 3;
        assert!(buf[center] < 1e-6 && buf[center + 1] < 1e-6 && buf[center + 2] < 1e-6);
    }

    #[test]
    fn kerr_newman_properties_exact() {
        let rn = compute_kerr_newman_properties(1.0, 0.0, 0.8).unwrap();
        assert!((rn.outer_horizon - 1.6).abs() < 1e-12);
        assert!((rn.inner_horizon - 0.4).abs() < 1e-12);
        let r_ph_exact = 0.5 * (3.0 + (9.0 - 8.0 * 0.64_f64).sqrt());
        assert!((rn.prograde_photon_orbit - r_ph_exact).abs() < 1e-8);
        assert!(rn.prograde_isco < 6.0);

        let kn = compute_kerr_newman_properties(1.0, 0.6, 0.6).unwrap();
        let expected_rp = 1.0 + (1.0 - 0.72_f64).sqrt();
        assert!((kn.outer_horizon - expected_rp).abs() < 1e-12);
    }
}
