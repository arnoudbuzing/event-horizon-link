//! Exact Kerr (rotating) spacetime null geodesic raytracer in Boyer-Lindquist
//! coordinates using Mino-time Hamiltonian RK4 integration and a ZAMO camera.

use std::f64::consts::PI;

use crate::physics::{compute_black_hole_properties, BackgroundTexture, Vec3};

/// Parameters for the Kerr (rotating) black hole raytracer.
#[derive(Copy, Clone, Debug)]
pub struct KerrRenderParams {
    pub width: usize,
    pub height: usize,
    pub mass: f64,
    /// Dimensionless spin `a* = J / M^2` in `(-1, 1)`.
    pub spin_dimless: f64,
    pub camera_distance: f64,
    pub inclination_deg: f64,
    pub disk_inner: f64,
    pub disk_outer: f64,
    pub fov_deg: f64,
    pub show_disk: bool,
    pub disk_phase: f64,
    pub hotspot_intensity: f64,
}

/// Phase-space state in Boyer-Lindquist coordinates using `mu = cos(theta)` and
/// `v_mu = d(mu)/d(lambda') = -sin(theta) * p_theta` (completely free of polar singularities).
/// Conserved quantities along each null geodesic are `E = 1`, `L = p_phi`, and Carter's `Q`.
#[derive(Copy, Clone, Debug)]
struct KerrState {
    r: f64,
    mu: f64,
    phi: f64,
    pr: f64,
    vmu: f64,
}

/// Evaluates the Mino-time radial/angular null constraint
/// `2 * Sigma * H = Delta * pr^2 - P(r)^2/Delta + (L - a)^2 + Q`
/// combined with the exact Carter `mu` invariant (identically 0 along exact null geodesics).
#[cfg(test)]
fn kerr_hamiltonian(s: KerrState, mass: f64, a: f64, l: f64, q: f64) -> f64 {
    let r2 = s.r * s.r;
    let a2 = a * a;
    let delta = r2 - 2.0 * mass * s.r + a2;
    let p_r_term = r2 + a2 - a * l;
    let radial_err = 0.5 * (delta * s.pr * s.pr - (p_r_term * p_r_term) / delta + (l - a) * (l - a) + q);
    let mu2 = s.mu * s.mu;
    let angular_err = 0.5 * (s.vmu * s.vmu - (q - (q + l * l - a2) * mu2 - a2 * mu2 * mu2));
    radial_err.abs() + angular_err.abs()
}

/// Exact Mino-time Hamiltonian derivatives `(dr, dmu, dphi, dpr, dvmu) / dlambda'`.
/// Uses the polynomial Carter equation `d^2(mu)/dlambda'^2 = -(Q + L^2 - a^2)*mu - 2*a^2*mu^3`,
/// which has zero coordinate singularities at the poles `mu = +/- 1`.
#[inline]
fn kerr_derivs(s: KerrState, mass: f64, a: f64, l: f64, q: f64) -> KerrState {
    let r = s.r;
    let r2 = r * r;
    let a2 = a * a;
    let delta = (r2 - 2.0 * mass * r + a2).max(1e-9);
    let p_term = r2 + a2 - a * l;

    let sin2 = (1.0 - s.mu * s.mu).max(1e-6);

    let dr = delta * s.pr;
    let dmu = s.vmu;
    let dphi = (a * p_term) / delta + l / sin2 - a;

    let dpr = -(r - mass) * s.pr * s.pr
        + (2.0 * r * p_term * delta - (r - mass) * p_term * p_term) / (delta * delta);
    let dvmu = -(q + l * l - a2) * s.mu - 2.0 * a2 * s.mu * s.mu * s.mu;

    KerrState {
        r: dr,
        mu: dmu,
        phi: dphi,
        pr: dpr,
        vmu: dvmu,
    }
}

#[inline]
fn add_scaled(s: KerrState, k: KerrState, h: f64) -> KerrState {
    KerrState {
        r: s.r + h * k.r,
        mu: s.mu + h * k.mu,
        phi: s.phi + h * k.phi,
        pr: s.pr + h * k.pr,
        vmu: s.vmu + h * k.vmu,
    }
}

#[inline]
fn kerr_rk4_step(s: KerrState, mass: f64, a: f64, l: f64, q: f64, h: f64) -> KerrState {
    let k1 = kerr_derivs(s, mass, a, l, q);
    let k2 = kerr_derivs(add_scaled(s, k1, 0.5 * h), mass, a, l, q);
    let k3 = kerr_derivs(add_scaled(s, k2, 0.5 * h), mass, a, l, q);
    let k4 = kerr_derivs(add_scaled(s, k3, h), mass, a, l, q);

    KerrState {
        r: s.r + (h / 6.0) * (k1.r + 2.0 * k2.r + 2.0 * k3.r + k4.r),
        mu: (s.mu + (h / 6.0) * (k1.mu + 2.0 * k2.mu + 2.0 * k3.mu + k4.mu)).clamp(-1.0, 1.0),
        phi: s.phi + (h / 6.0) * (k1.phi + 2.0 * k2.phi + 2.0 * k3.phi + k4.phi),
        pr: s.pr + (h / 6.0) * (k1.pr + 2.0 * k2.pr + 2.0 * k3.pr + k4.pr),
        vmu: s.vmu + (h / 6.0) * (k1.vmu + 2.0 * k2.vmu + 2.0 * k3.vmu + k4.vmu),
    }
}

/// Initializes the exact **forward-in-time** null geodesic `(KerrState, L, Q)` arriving at a
/// ZAMO camera at `(r0, theta0, 0)` from screen-plane coordinates `(px, py)`.
/// Integrate backward along this geodesic using a negative Mino-time step `-h`.
fn init_zamo_ray(r0: f64, theta0: f64, mass: f64, a: f64, px: f64, py: f64) -> (KerrState, f64, f64) {
    let sin0 = theta0.sin().max(1e-6);
    let cos0 = theta0.cos();
    let r2 = r0 * r0;
    let a2 = a * a;

    let sigma0 = r2 + a2 * cos0 * cos0;
    let delta0 = r2 - 2.0 * mass * r0 + a2;
    let big_a0 = (r2 + a2) * (r2 + a2) - a2 * delta0 * sin0 * sin0;
    let omega0 = 2.0 * mass * a * r0 / big_a0;
    let alpha0 = (sigma0 * delta0 / big_a0).sqrt();

    // Camera view ray is (-1, -py, +px); the forward-in-time photon arriving at the camera
    // travels in the opposite spatial direction (+1, +py, -px) in the local ZAMO frame.
    let inv_norm = (1.0 + px * px + py * py).sqrt().recip();
    let n_r = inv_norm;
    let n_theta = py * inv_norm;
    let n_phi = -px * inv_norm;

    let pr_raw = (sigma0 / delta0).sqrt() * n_r;
    let ptheta_raw = sigma0.sqrt() * n_theta;
    let l_raw = (big_a0 / sigma0).sqrt() * sin0 * n_phi;
    let energy = (alpha0 + omega0 * l_raw).max(1e-9);

    let pr = pr_raw / energy;
    let ptheta = ptheta_raw / energy;
    let l = l_raw / energy;
    let q = ptheta * ptheta + cos0 * cos0 * ((l * l) / (sin0 * sin0) - a2);

    let state = KerrState {
        r: r0,
        mu: cos0,
        phi: 0.0,
        pr,
        vmu: -sin0 * ptheta,
    };
    (state, l, q)
}

#[inline]
fn hash_u64(mut x: u64) -> u64 {
    x ^= x >> 33;
    x = x.wrapping_mul(0xff51afd7ed558ccd);
    x ^= x >> 33;
    x = x.wrapping_mul(0xc4ceb9fe1a85ec53);
    x ^= x >> 33;
    x
}

fn sample_starfield_spherical(theta: f64, phi: f64) -> [f64; 3] {
    let dir = Vec3::new(
        theta.sin() * phi.cos(),
        theta.cos(),
        theta.sin() * phi.sin(),
    );
    let band = (-((dir.y * 0.85 + dir.x * 0.35).powi(2)) * 18.0).exp();
    let mut r = 0.008 + 0.016 * band;
    let mut g = 0.010 + 0.020 * band;
    let mut b = 0.018 + 0.036 * band;

    let phi_wrapped = phi.rem_euclid(2.0 * PI);
    let n_theta = 180.0;
    let n_phi = 360.0;
    let it = (theta / PI * n_theta).floor() as i64;
    let ip = (phi_wrapped / (2.0 * PI) * n_phi).floor() as i64;
    let ft = (theta / PI * n_theta) - it as f64 - 0.5;
    let fp = (phi_wrapped / (2.0 * PI) * n_phi) - ip as f64 - 0.5;

    let h = hash_u64(((it as u64).wrapping_mul(73856093)) ^ ((ip as u64).wrapping_mul(19349663)));
    if (h & 0xFF) < 6 {
        let jx = (((h >> 8) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let jy = (((h >> 16) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let dist2 = (ft - jx).powi(2) + (fp - jy).powi(2);
        let intensity =
            (-dist2 * 45.0).exp() * (0.45 + 0.55 * (((h >> 24) & 0xFF) as f64 / 255.0));
        let tint = ((h >> 32) & 0xFF) as f64 / 255.0;
        r += intensity * (0.85 + 0.15 * tint);
        g += intensity * 0.92;
        b += intensity * (1.0 - 0.2 * tint);
    }
    [r, g, b]
}

fn blackbody_rgb(temp_norm: f64, brightness: f64) -> [f64; 3] {
    let t = temp_norm.clamp(0.0, 1.6);
    let r = (1.15 * t.powf(0.55)).clamp(0.0, 1.35);
    let g = (0.95 * t.powf(1.15)).clamp(0.0, 1.25);
    let b = (0.88 * t.powf(2.05)).clamp(0.0, 1.20);
    [r * brightness, g * brightness, b * brightness]
}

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

/// Traces a single Kerr camera ray and returns `(captured, tone_mapped_rgb)`.
fn trace_kerr_pixel_ray(
    r0: f64,
    theta0: f64,
    px: f64,
    py: f64,
    p: &KerrRenderParams,
    r_horizon: f64,
    bg_tex: Option<BackgroundTexture<'_>>,
) -> (bool, [f64; 3]) {
    let mass = p.mass;
    let a = p.spin_dimless * mass;
    let r_escape = p.camera_distance.max(p.disk_outer) * 2.5;

    let (mut state, l, q) = init_zamo_ray(r0, theta0, mass, a, px, py);

    let mut accum = [0.0_f64; 3];
    let mut transmittance = 1.0_f64;
    let mut captured = false;

    let max_steps = 520;
    for _ in 0..max_steps {
        if !state.r.is_finite() || !state.mu.is_finite() {
            captured = true;
            break;
        }
        if state.r <= r_horizon * 1.015 {
            captured = true;
            break;
        }
        // Moving backward in Mino time (-h), dr/d(-lambda') = -Delta * pr > 0 when pr < 0.
        if state.r > r_escape && state.pr < 0.0 {
            break;
        }

        // Mino-time step size: since dr/dlambda' ~ r^2 pr ~ r^2, choose h ~ 0.085 / r,
        // tighten near the horizon and equatorial plane (mu = 0), and bound |dphi * h|
        // near the coordinate poles so phi integrates smoothly across pole passages.
        let dist_horizon = ((state.r - r_horizon) / mass).clamp(0.04, 4.0);
        let near_eq = (state.mu.abs() / 0.35).clamp(0.35, 1.0);
        let sin2_cur = (1.0 - state.mu * state.mu).max(1e-6);
        let polar_cap = if l.abs() > 1e-4 {
            0.15 * sin2_cur / l.abs()
        } else {
            1.0
        };
        let h = (0.085 * near_eq * (dist_horizon / 2.0).min(1.0) / state.r.max(mass))
            .min(polar_cap)
            .clamp(0.0002 / mass, 0.045 / mass);

        let next = kerr_rk4_step(state, mass, a, l, q, -h);

        // Equatorial plane crossing (mu = cos(theta) = 0)
        let d0 = state.mu;
        let d1 = next.mu;
        if p.show_disk && ((d0 > 0.0 && d1 <= 0.0) || (d0 < 0.0 && d1 >= 0.0)) {
            let frac = d0.abs() / (d0.abs() + d1.abs() + 1e-12);
            let r_hit = state.r + frac * (next.r - state.r);
            let phi_hit = state.phi + frac * (next.phi - state.phi);

            if r_hit >= p.disk_inner && r_hit <= p.disk_outer {
                let u = (r_hit - p.disk_inner) / (p.disk_outer - p.disk_inner);
                let inner_fade = (u * 16.0).clamp(0.0, 1.0);
                let outer_fade = ((1.0 - u) * 3.0).clamp(0.0, 1.0);
                let radial = inner_fade * outer_fade * (p.disk_inner / r_hit).powf(1.65);

                // Exact Kerr circular equatorial Keplerian orbit redshift factor:
                //   Omega_K = sqrt(M) / (r^(3/2) + a * sqrt(M))
                //   u^t = (r^(3/2) + a*sqrt(M)) / sqrt(r^3 - 3 M r^2 + 2 a sqrt(M) r^(3/2))
                //   g = 1 / (u^t * (1 - Omega_K * L))
                let sqrt_m = mass.sqrt();
                let r_32 = r_hit * r_hit.sqrt();
                let denom_omega = r_32 + a * sqrt_m;
                let omega_k = sqrt_m / denom_omega;
                let metric_norm = r_hit * r_hit * r_hit - 3.0 * mass * r_hit * r_hit
                    + 2.0 * a * sqrt_m * r_32;

                // Subtle Keplerian spiral filaments (differentially rotated by disk_phase)
                let phi_rot = phi_hit - omega_k * p.disk_phase;
                let rings = 0.78
                    + 0.14 * (r_hit * 2.6 + phi_rot * 2.0).sin()
                    + 0.08 * (r_hit * 5.8 - phi_rot * 3.0).cos();

                let g_factor = if metric_norm > 1e-6 {
                    let u_t = denom_omega / metric_norm.sqrt();
                    let denom = u_t * (1.0 - omega_k * l);
                    if denom > 0.05 {
                        (1.0 / denom).clamp(0.20, 2.8)
                    } else {
                        2.8
                    }
                } else {
                    0.5
                };

                let mut brightness = radial * rings * g_factor.powf(2.7) * 1.45;
                let mut temp_norm = (0.48 + 0.65 * (1.0 - u)) * g_factor.powf(0.75);

                // Optional orbiting relativistic plasma hot spot near the ISCO
                if p.hotspot_intensity > 0.0 {
                    let r_spot = (p.disk_inner * 1.35).min(p.disk_outer * 0.65);
                    let omega_spot = sqrt_m / (r_spot * r_spot.sqrt() + a * sqrt_m);
                    let phi_spot = omega_spot * p.disk_phase;
                    let hx = r_hit * phi_hit.cos();
                    let hz = r_hit * phi_hit.sin();
                    let sx = r_spot * phi_spot.cos();
                    let sz = r_spot * phi_spot.sin();
                    let dx = hx - sx;
                    let dz = hz - sz;
                    let sigma = (0.28 * r_spot).max(0.75 * mass);
                    let blob = (-(dx * dx + dz * dz) / (2.0 * sigma * sigma)).exp();
                    let flare = p.hotspot_intensity * blob * g_factor.powf(3.0);
                    brightness += flare * 2.6;
                    temp_norm += flare * 0.70;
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

        state = next;
    }

    if !captured && transmittance > 0.02 {
        let theta_final = state.mu.clamp(-1.0, 1.0).acos();
        let bg = match bg_tex {
            Some(tex) => tex.sample_equirectangular(theta_final, state.phi),
            None => sample_starfield_spherical(theta_final, state.phi),
        };
        accum[0] += transmittance * bg[0];
        accum[1] += transmittance * bg[1];
        accum[2] += transmittance * bg[2];
    }

    (captured, [tonemap(accum[0]), tonemap(accum[1]), tonemap(accum[2])])
}

/// Renders a rotating Kerr black hole with a lensed relativistic accretion disk
/// and optional equirectangular background skybox.
/// Returns a flat `height * width * 3` RGB f64 buffer in row-major order (top to bottom).
pub fn render_kerr_black_hole_image(
    p: &KerrRenderParams,
    bg_tex: Option<BackgroundTexture<'_>>,
) -> Vec<f64> {
    let w = p.width;
    let h = p.height;
    let mut buf = vec![0.0_f64; w * h * 3];

    let props = compute_black_hole_properties(p.mass, p.spin_dimless)
        .expect("validated Kerr black hole parameters");
    let r_horizon = props.outer_horizon;

    // Boyer-Lindquist polar angle theta0 = pi/2 - inclination
    let inc = p.inclination_deg.clamp(-85.0, 85.0).to_radians();
    let theta0 = 0.5 * PI - inc;
    let r0 = p.camera_distance;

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
                        let (_, rgb) =
                            trace_kerr_pixel_ray(r0, theta0, px, py, p, r_horizon, bg_tex);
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
    fn kerr_null_hamiltonian_conserved() {
        let mass = 1.0;
        let a = 0.95;
        let (mut state, l, q) = init_zamo_ray(20.0, 1.3, mass, a, 0.25, 0.12);
        let h0 = kerr_hamiltonian(state, mass, a, l, q);
        assert!(h0.abs() < 1e-11, "initial H should be 0, got {}", h0);

        for _ in 0..120 {
            let h = 0.02 / state.r.max(1.0);
            state = kerr_rk4_step(state, mass, a, l, q, -h);
        }
        let h1 = kerr_hamiltonian(state, mass, a, l, q);
        assert!(h1.abs() < 1e-6, "H drifted to {}", h1);
    }

    #[test]
    fn high_spin_kerr_shadow_is_asymmetric() {
        // For prograde spin a* = 0.98 viewed equatorially (inclination = 0),
        // frame dragging shifts the shadow in the +px direction (prograde side flattened).
        let p = KerrRenderParams {
            width: 64,
            height: 36,
            mass: 1.0,
            spin_dimless: 0.98,
            camera_distance: 20.0,
            inclination_deg: 0.0,
            disk_inner: 2.0,
            disk_outer: 16.0,
            fov_deg: 45.0,
            show_disk: true,
            disk_phase: 0.0,
            hotspot_intensity: 0.0,
        };
        let r_horizon = compute_black_hole_properties(1.0, 0.98).unwrap().outer_horizon;

        // Find left and right shadow edges along the equatorial scanline (py = 0)
        let mut left_edge = 0.0_f64;
        let mut right_edge = 0.0_f64;
        for i in 0..=200 {
            let px = -0.5 + (i as f64) * 0.005;
            let (cap, _) = trace_kerr_pixel_ray(20.0, 0.5 * PI, px, 0.0, &p, r_horizon, None);
            if cap {
                if left_edge == 0.0 {
                    left_edge = px;
                }
                right_edge = px;
            }
        }
        let center = 0.5 * (left_edge + right_edge);
        assert!(
            center > 0.05,
            "expected Kerr shadow shifted to +px (frame dragging), got left={}, right={}, center={}",
            left_edge,
            right_edge,
            center
        );
    }

    #[test]
    fn render_kerr_small_image_valid_rgb() {
        let p = KerrRenderParams {
            width: 32,
            height: 24,
            mass: 1.0,
            spin_dimless: 0.95,
            camera_distance: 18.0,
            inclination_deg: 14.0,
            disk_inner: 2.0,
            disk_outer: 16.0,
            fov_deg: 45.0,
            show_disk: true,
            disk_phase: 0.0,
            hotspot_intensity: 0.0,
        };
        let buf = render_kerr_black_hole_image(&p, None);
        assert_eq!(buf.len(), 32 * 24 * 3);
        assert!(buf.iter().all(|&v| v.is_finite() && (0.0..=1.0).contains(&v)));
    }
}
