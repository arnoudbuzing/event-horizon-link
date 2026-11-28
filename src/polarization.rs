//! Walker-Penrose polarized synchrotron raytracing and relativistic X-ray Fe K-alpha
//! line-profile integration in Kerr spacetime.

use std::f64::consts::PI;

use crate::kerr::{disk_kepler_and_g, init_zamo_ray_dir, kerr_rk4_step, KerrState};
use crate::physics::compute_kerr_newman_properties;

/// Fluid-frame accretion disk magnetic field geometry.
/// 0 = Toroidal, 1 = Radial, 2 = Vertical (poloidal), 3 = Helical
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum MagneticFieldMode {
    Toroidal = 0,
    Radial = 1,
    Vertical = 2,
    Helical = 3,
}

impl MagneticFieldMode {
    pub fn from_i64(v: i64) -> Self {
        match v {
            0 => Self::Toroidal,
            1 => Self::Radial,
            2 => Self::Vertical,
            _ => Self::Helical,
        }
    }

    #[inline]
    fn unit_vec(self) -> [f64; 3] {
        // Ordered in local ZAMO-boosted spherical frame (e_r, e_theta, e_phi)
        match self {
            Self::Toroidal => [0.0, 0.0, 1.0],
            Self::Radial => [1.0, 0.0, 0.0],
            Self::Vertical => [0.0, -1.0, 0.0],
            Self::Helical => {
                let raw = [0.45_f64, -0.35_f64, 0.82_f64];
                let n = (raw[0] * raw[0] + raw[1] * raw[1] + raw[2] * raw[2]).sqrt();
                [raw[0] / n, raw[1] / n, raw[2] / n]
            }
        }
    }
}

#[derive(Copy, Clone, Debug)]
pub struct PolarizationRenderParams {
    pub width: usize,
    pub height: usize,
    pub mass: f64,
    pub spin_dimless: f64,
    pub camera_distance: f64,
    pub inclination_deg: f64,
    pub disk_inner: f64,
    pub disk_outer: f64,
    pub fov_deg: f64,
    pub field_mode: MagneticFieldMode,
}

/// Computes `(I, Q, U)` Stokes contribution via exact Walker-Penrose parallel transport
/// at an equatorial disk hit `(r_hit, state, l)` onto observer screen `(alpha, beta)`.
fn disk_hit_stokes(
    r: f64,
    state: KerrState,
    mass: f64,
    a: f64,
    l: f64,
    alpha: f64,
    beta: f64,
    theta0: f64,
    disk_inner: f64,
    disk_outer: f64,
    field_mode: MagneticFieldMode,
) -> (f64, f64, f64) {
    let r2 = r * r;
    let a2 = a * a;
    let delta = (r2 - 2.0 * mass * r + a2).max(1e-7);
    let sigma = r2;
    let big_a = ((r2 + a2) * (r2 + a2) - a2 * delta).max(1e-7);
    let p_term = r2 + a2 - a * l;

    // Boyer-Lindquist contravariant null 4-momentum k^mu at theta = pi/2
    let kt = ((r2 + a2) * p_term / delta + a * (l - a)) / sigma;
    let kr = (delta * state.pr) / sigma;
    let kth = -state.vmu / sigma;
    let kph = (a * p_term / delta + l - a) / sigma;

    // Project k^mu into local ZAMO orthonormal tetrad
    let alpha_z = (sigma * delta / big_a).sqrt().max(1e-6);
    let omega_z = 2.0 * mass * a * r / big_a;
    let sqrt_delta_sig = (sigma / delta).sqrt();
    let sqrt_big_a_sig = (big_a / sigma).sqrt();
    let sqrt_sig = sigma.sqrt();

    let kz_t = alpha_z * kt;
    let kz_r = sqrt_delta_sig * kr;
    let kz_th = sqrt_sig * kth;
    let kz_ph = sqrt_big_a_sig * (kph - omega_z * kt);

    // Boost into co-moving Keplerian disk fluid frame along +e_phi
    let (omega_k, g_factor) = disk_kepler_and_g(r, mass, a, 0.0, l);
    let v_orb = ((sqrt_big_a_sig / alpha_z) * (omega_k - omega_z)).clamp(-0.92, 0.92);
    let gamma_orb = (1.0 - v_orb * v_orb).max(1e-4).sqrt().recip();

    let kf_r = kz_r;
    let kf_th = kz_th;
    let kf_ph = gamma_orb * (kz_ph - v_orb * kz_t);

    // Fluid-frame electric polarization vector f_f = k_f x b_f
    let b_f = field_mode.unit_vec();
    let fx = kf_th * b_f[2] - kf_ph * b_f[1];
    let fy = kf_ph * b_f[0] - kf_r * b_f[2];
    let fz = kf_r * b_f[1] - kf_th * b_f[0];

    let k_mag = (kf_r * kf_r + kf_th * kf_th + kf_ph * kf_ph).sqrt().max(1e-12);
    let f_mag = (fx * fx + fy * fy + fz * fz).sqrt();
    if f_mag < 1e-12 {
        return (0.0, 0.0, 0.0);
    }
    let sin_pitch = (f_mag / k_mag).clamp(0.0, 1.0);
    let ff_r = fx / f_mag;
    let ff_th = fy / f_mag;
    let ff_ph = fz / f_mag;

    // Boost f_f back into ZAMO frame, then Boyer-Lindquist f^mu
    let fz_t = gamma_orb * v_orb * ff_ph;
    let fz_ph = gamma_orb * ff_ph;
    let fz_r = ff_r;
    let fz_th = ff_th;

    let ft = fz_t / alpha_z;
    let fr = fz_r / sqrt_delta_sig;
    let fth = fz_th / sqrt_sig;
    let fph = fz_ph / sqrt_big_a_sig + omega_z * ft;

    // Exact Walker-Penrose constant kappa = kappa1 + i*kappa2 at theta = pi/2
    let a1 = kt * fr - kr * ft + a * (kr * fph - kph * fr);
    let a2 = (r2 + a2) * (kph * fth - kth * fph) - a * (kt * fth - kth * ft);
    let kappa1 = r * a1;
    let kappa2 = -r * a2;

    // Project onto observer sky-plane EVPA (e_alpha, e_beta)
    let mu_s = alpha + a * theta0.sin();
    let denom = (mu_s * mu_s + beta * beta).max(1e-12);
    let ea = (mu_s * kappa1 - beta * kappa2) / denom;
    let eb = (beta * kappa1 + mu_s * kappa2) / denom;
    let e_norm = (ea * ea + eb * eb).sqrt().max(1e-12);
    let ea = ea / e_norm;
    let eb = eb / e_norm;

    let u = (r - disk_inner) / (disk_outer - disk_inner);
    let inner_fade = (u * 14.0).clamp(0.0, 1.0);
    let outer_fade = ((1.0 - u) * 3.0).clamp(0.0, 1.0);
    let emiss = inner_fade * outer_fade * (disk_inner / r).powf(2.0) * g_factor.powf(3.3) * sin_pitch.powf(1.5);

    let p_frac = 0.72 * (ea * ea + eb * eb); // intrinsic synchrotron polarization fraction ~ 0.72
    let q_stokes = emiss * p_frac * (ea * ea - eb * eb);
    let u_stokes = emiss * p_frac * (2.0 * ea * eb);
    (emiss, q_stokes, u_stokes)
}

/// Renders EHT-style Stokes `(I, Q, U)` synchrotron emission map in Kerr spacetime
/// using exact Walker-Penrose parallel transport.
/// Returns flat `height * width * 3` Vec of `[I, Q, U]` per pixel.
pub fn render_kerr_polarization_stokes(p: &PolarizationRenderParams) -> Vec<f64> {
    let w = p.width;
    let h = p.height;
    let mut buf = vec![0.0_f64; w * h * 3];

    let props = compute_kerr_newman_properties(p.mass, p.spin_dimless, 0.0)
        .expect("validated Kerr params");
    let r_horizon = props.outer_horizon;
    let mass = p.mass;
    let a = p.spin_dimless * mass;

    let inc = p.inclination_deg.clamp(-85.0, 85.0).to_radians();
    let theta0 = 0.5 * PI - inc;
    let sin0 = theta0.sin().max(1e-6);
    let r0 = p.camera_distance;
    let r_escape = p.camera_distance.max(p.disk_outer) * 2.5;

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
                        let inv = (1.0 + px * px + py * py).sqrt().recip();

                        let (mut state, l, q, _) = init_zamo_ray_dir(
                            r0,
                            theta0,
                            0.0,
                            mass,
                            a,
                            0.0,
                            inv,
                            py * inv,
                            -px * inv,
                            false,
                        );
                        let alpha = -l / sin0;
                        let beta = -state.vmu / sin0;

                        let mut si = 0.0_f64;
                        let mut sq = 0.0_f64;
                        let mut su = 0.0_f64;
                        let mut trans = 1.0_f64;

                        for _ in 0..420 {
                            if !state.r.is_finite() || !state.mu.is_finite() || state.r <= r_horizon * 1.015 {
                                break;
                            }
                            if state.r > r_escape && state.pr < 0.0 {
                                break;
                            }
                            let dist_h = ((state.r - r_horizon) / mass).clamp(0.04, 4.0);
                            let near_eq = (state.mu.abs() / 0.35).clamp(0.35, 1.0);
                            let sin2_cur = (1.0 - state.mu * state.mu).max(1e-6);
                            let polar_cap = if l.abs() > 1e-4 { 0.15 * sin2_cur / l.abs() } else { 1.0 };
                            let step = (0.09 * near_eq * (dist_h / 2.0).min(1.0) / state.r.max(mass))
                                .min(polar_cap)
                                .clamp(0.0002 / mass, 0.05 / mass);

                            let next = kerr_rk4_step(state, mass, a, 0.0, l, q, -step);
                            let d0 = state.mu;
                            let d1 = next.mu;
                            if (d0 > 0.0 && d1 <= 0.0) || (d0 < 0.0 && d1 >= 0.0) {
                                let frac = d0.abs() / (d0.abs() + d1.abs() + 1e-12);
                                let r_hit = state.r + frac * (next.r - state.r);
                                if r_hit >= p.disk_inner && r_hit <= p.disk_outer {
                                    let hit_state = KerrState {
                                        r: r_hit,
                                        mu: 0.0,
                                        phi: state.phi + frac * (next.phi - state.phi),
                                        pr: state.pr + frac * (next.pr - state.pr),
                                        vmu: state.vmu + frac * (next.vmu - state.vmu),
                                    };
                                    let (di, dq, du) = disk_hit_stokes(
                                        r_hit,
                                        hit_state,
                                        mass,
                                        a,
                                        l,
                                        alpha,
                                        beta,
                                        theta0,
                                        p.disk_inner,
                                        p.disk_outer,
                                        p.field_mode,
                                    );
                                    si += trans * di;
                                    sq += trans * dq;
                                    su += trans * du;
                                    trans *= 0.48;
                                    if trans < 0.04 {
                                        break;
                                    }
                                }
                            }
                            state = next;
                        }

                        let off = (local_y * w + x) * 3;
                        chunk[off] = si;
                        chunk[off + 1] = sq;
                        chunk[off + 2] = su;
                    }
                }
            });
        }
    });

    buf
}

/// Computes a relativistically broadened emission line profile (e.g. Fe K-alpha) over energy ratio
/// `g = E_obs / E_emit` in `[g_min, g_max]`. Returns flat `n_bins * 2` Vec of `[g, normalizedFlux]`.
#[allow(clippy::too_many_arguments)]
pub fn compute_kerr_line_profile(
    mass: f64,
    spin_dimless: f64,
    charge_dimless: f64,
    inclination_deg: f64,
    disk_inner: f64,
    disk_outer: f64,
    emissivity_index: f64,
    n_bins: usize,
    g_min: f64,
    g_max: f64,
    resolution: usize,
) -> Vec<f64> {
    let bins = n_bins.max(16);
    let res = resolution.clamp(32, 600);
    let props = compute_kerr_newman_properties(mass, spin_dimless, charge_dimless)
        .expect("validated Kerr-Newman params");
    let r_horizon = props.outer_horizon;
    let a = spin_dimless * mass;
    let q_c = charge_dimless * mass;
    let q_c2 = q_c * q_c;

    let inc = inclination_deg.clamp(1.0, 88.0).to_radians();
    let theta0 = 0.5 * PI - inc;
    let r0 = (disk_outer * 3.5).max(50.0 * mass);
    let half_span = 1.25 * disk_outer;
    let tan_half_fov = half_span / r0;
    let r_escape = r0 * 1.4;
    let dg = (g_max - g_min) / (bins as f64);

    let trace_row = |y: usize| -> Vec<f64> {
        let mut local_hist = vec![0.0_f64; bins];
        let ndc_y = 1.0 - 2.0 * (y as f64 + 0.5) / res as f64;
        let py = ndc_y * tan_half_fov;
        for x in 0..res {
            let ndc_x = 2.0 * (x as f64 + 0.5) / res as f64 - 1.0;
            let px = ndc_x * tan_half_fov;
            let inv = (1.0 + px * px + py * py).sqrt().recip();

            let (mut state, l, q, _) = init_zamo_ray_dir(
                r0,
                theta0,
                0.0,
                mass,
                a,
                q_c2,
                inv,
                py * inv,
                -px * inv,
                false,
            );

            for _ in 0..380 {
                if !state.r.is_finite() || !state.mu.is_finite() || state.r <= r_horizon * 1.015 {
                    break;
                }
                if state.r > r_escape && state.pr < 0.0 {
                    break;
                }
                let dist_h = ((state.r - r_horizon) / mass).clamp(0.05, 4.0);
                let sin2_cur = (1.0 - state.mu * state.mu).max(1e-6);
                let polar_cap = if l.abs() > 1e-4 { 0.16 * sin2_cur / l.abs() } else { 1.0 };
                let step = (0.095 * (dist_h / 2.0).min(1.0) / state.r.max(mass))
                    .min(polar_cap)
                    .clamp(0.0003 / mass, 0.055 / mass);

                let next = kerr_rk4_step(state, mass, a, q_c2, l, q, -step);
                let d0 = state.mu;
                let d1 = next.mu;
                if (d0 > 0.0 && d1 <= 0.0) || (d0 < 0.0 && d1 >= 0.0) {
                    let frac = d0.abs() / (d0.abs() + d1.abs() + 1e-12);
                    let r_hit = state.r + frac * (next.r - state.r);
                    if r_hit >= disk_inner && r_hit <= disk_outer {
                        let (_, g_factor) = disk_kepler_and_g(r_hit, mass, a, q_c2, l);
                        let weight = g_factor.powi(3) * (r_hit / disk_inner).powf(-emissivity_index);
                        let f_bin = (g_factor - g_min) / dg - 0.5;
                        let b0 = f_bin.floor() as isize;
                        let t = f_bin - b0 as f64;
                        if b0 >= 0 && (b0 as usize) < bins {
                            local_hist[b0 as usize] += weight * (1.0 - t);
                        }
                        if b0 + 1 >= 0 && ((b0 + 1) as usize) < bins {
                            local_hist[(b0 + 1) as usize] += weight * t;
                        }
                        break; // primary optically-thick disk surface dominates Fe K-alpha line
                    }
                }
                state = next;
            }
        }
        local_hist
    };

    let n_threads = std::thread::available_parallelism()
        .map(|n| n.get())
        .unwrap_or(4)
        .min(res);
    let rows_per_chunk = (res + n_threads - 1) / n_threads;

    let mut hist = vec![0.0_f64; bins];
    let partials: Vec<Vec<f64>> = std::thread::scope(|scope| {
        let mut handles = Vec::new();
        for chunk_idx in 0..n_threads {
            let y0 = chunk_idx * rows_per_chunk;
            let y1 = (y0 + rows_per_chunk).min(res);
            handles.push(scope.spawn(move || {
                let mut acc = vec![0.0_f64; bins];
                for y in y0..y1 {
                    let row = trace_row(y);
                    for i in 0..bins {
                        acc[i] += row[i];
                    }
                }
                acc
            }));
        }
        handles.into_iter().map(|h| h.join().unwrap()).collect()
    });
    for p_hist in partials {
        for i in 0..bins {
            hist[i] += p_hist[i];
        }
    }

    let max_val = hist.iter().cloned().fold(0.0_f64, f64::max).max(1e-12);
    let mut out = Vec::with_capacity(bins * 2);
    for (i, &val) in hist.iter().enumerate() {
        let g_center = g_min + (i as f64 + 0.5) * dg;
        out.push(g_center);
        out.push(val / max_val);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn face_on_radial_field_gives_azimuthal_evpa() {
        let p = PolarizationRenderParams {
            width: 32,
            height: 32,
            mass: 1.0,
            spin_dimless: 0.0,
            camera_distance: 22.0,
            inclination_deg: 82.0,
            disk_inner: 6.0,
            disk_outer: 14.0,
            fov_deg: 75.0,
            field_mode: MagneticFieldMode::Radial,
        };
        let buf = render_kerr_polarization_stokes(&p);
        assert_eq!(buf.len(), 32 * 32 * 3);
        assert!(buf.iter().all(|&v| v.is_finite()));

        // At top center (row ~ 7, col ~ 16), radial B-field produces horizontal (azimuthal) EVPA -> Q > 0
        let mut sum_top_q = 0.0;
        for r in 4..10 {
            let off = (r * 32 + 16) * 3;
            sum_top_q += buf[off + 1];
        }
        // At mid right (row ~ 16, col ~ 24), azimuthal EVPA is vertical -> Q < 0
        let mut sum_right_q = 0.0;
        for c in 21..27 {
            let off = (16 * 32 + c) * 3;
            sum_right_q += buf[off + 1];
        }
        assert!(sum_top_q > 0.0 && sum_right_q < 0.0, "expected azimuthal EVPA pattern: top Q={}, right Q={}", sum_top_q, sum_right_q);
    }

    #[test]
    fn high_spin_line_profile_has_stronger_red_wing() {
        let prof_0 = compute_kerr_line_profile(1.0, 0.0, 0.0, 35.0, 6.0, 18.0, 3.0, 64, 0.2, 1.3, 48);
        let prof_98 = compute_kerr_line_profile(1.0, 0.98, 0.0, 35.0, 1.65, 18.0, 3.0, 64, 0.2, 1.3, 48);
        let mut red_0 = 0.0;
        let mut red_98 = 0.0;
        for i in 0..64 {
            let g = prof_0[2 * i];
            if g < 0.55 {
                red_0 += prof_0[2 * i + 1];
                red_98 += prof_98[2 * i + 1];
            }
        }
        assert!(red_98 > red_0, "expected extremal Kerr red wing {} > Schwarzschild {}", red_98, red_0);
    }
}
