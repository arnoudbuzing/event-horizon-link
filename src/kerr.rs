//! Exact Kerr (rotating) spacetime null geodesic raytracer in Boyer-Lindquist
//! coordinates using Mino-time Hamiltonian RK4 integration and a ZAMO camera.

use std::f64::consts::PI;

use crate::physics::{compute_black_hole_properties, BackgroundTexture, Vec3};

/// Render mode for diagnostic visualizations.
/// 0 = Realistic, 1 = Redshift (g-factor), 2 = WindingNumber, 3 = TimeDelay
#[derive(Copy, Clone, Debug, PartialEq, Eq)]
pub enum RenderMode {
    Realistic = 0,
    Redshift = 1,
    WindingNumber = 2,
    TimeDelay = 3,
}

impl RenderMode {
    pub fn from_i64(v: i64) -> Self {
        match v {
            1 => Self::Redshift,
            2 => Self::WindingNumber,
            3 => Self::TimeDelay,
            _ => Self::Realistic,
        }
    }
}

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
    pub jet_intensity: f64,
    pub free_fall: bool,
    pub disk_thickness: f64,
    pub render_mode: RenderMode,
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
/// ZAMO (or radially free-falling) camera at `(r0, theta0, 0)` from screen-plane coordinates `(px, py)`.
/// Integrate backward along this geodesic using a negative Mino-time step `-h`.
fn init_zamo_ray(
    r0: f64,
    theta0: f64,
    mass: f64,
    a: f64,
    px: f64,
    py: f64,
    free_fall: bool,
) -> (KerrState, f64, f64, f64) {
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
    // travels in the opposite spatial direction (+1, +py, -px) in the local camera frame.
    let inv_norm = (1.0 + px * px + py * py).sqrt().recip();
    let mut n_r = inv_norm;
    let n_theta = py * inv_norm;
    let n_phi = -px * inv_norm;
    let mut local_e = 1.0_f64;

    // Optional radial free-fall Lorentz boost (observer falling inward along -e_r at beta = sqrt(2 M r / (r^2 + a^2)))
    if free_fall {
        let beta = ((2.0 * mass * r0) / (r2 + a2)).clamp(0.0, 0.96).sqrt();
        let gamma = (1.0 - beta * beta).max(1e-4).sqrt().recip();
        // Transform from free-falling frame to static ZAMO frame (boost velocity -beta along e_r)
        let e_zamo = gamma * (1.0 - beta * n_r);
        let nr_zamo = gamma * (n_r - beta);
        local_e = e_zamo.max(1e-6);
        n_r = nr_zamo;
    }

    let pr_raw = (sigma0 / delta0).sqrt() * n_r;
    let ptheta_raw = sigma0.sqrt() * n_theta;
    let l_raw = (big_a0 / sigma0).sqrt() * sin0 * n_phi;
    let energy = (alpha0 * local_e + omega0 * l_raw).max(1e-9);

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
    (state, l, q, local_e)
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

fn colormap_redshift(g: f64) -> [f64; 3] {
    // Deep red (g ~ 0.35) -> warm orange -> white (g = 1.0) -> cyan -> electric blue (g ~ 1.9)
    if g < 1.0 {
        let t = ((g - 0.30) / 0.70).clamp(0.0, 1.0);
        [0.45 + 0.55 * t, 0.12 + 0.88 * t.powf(1.4), 0.08 + 0.92 * t.powf(2.2)]
    } else {
        let t = ((g - 1.0) / 0.90).clamp(0.0, 1.0);
        [1.0 - 0.78 * t, 1.0 - 0.25 * t, 1.0]
    }
}

fn colormap_plasma(t_in: f64) -> [f64; 3] {
    let t = t_in.clamp(0.0, 1.0);
    let r = (0.05 + 1.15 * t.powf(0.75)).clamp(0.0, 1.0);
    let g = (0.04 + 0.95 * (t * 1.4 - 0.35).max(0.0).powf(1.2)).clamp(0.0, 1.0);
    let b = (0.28 + 0.65 * (PI * t).sin() - 0.22 * t).clamp(0.0, 1.0);
    [r, g, b]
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

    let (mut state, l, q, local_e) = init_zamo_ray(r0, theta0, mass, a, px, py, p.free_fall);

    let mut accum = [0.0_f64; 3];
    let mut transmittance = 1.0_f64;
    let mut captured = false;
    let mut first_g_factor = 0.0_f64;
    let mut total_dphi = 0.0_f64;
    let mut total_path = 0.0_f64;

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
        total_dphi += (next.phi - state.phi).abs();
        total_path += state.r * state.r * h;

        // Volumetric polar relativistic jets (Blandford-Znajek parabolic funnel along +/- z)
        if p.jet_intensity > 0.0 && p.render_mode == RenderMode::Realistic {
            let sin_th = (1.0 - state.mu * state.mu).max(0.0).sqrt();
            let rho = state.r * sin_th;
            let z = state.r * state.mu;
            let az = z.abs();
            if az > r_horizon * 1.15 && az < 22.0 * mass {
                let r_funnel = r_horizon * (0.42 + 0.24 * (az / mass).powf(0.72));
                if rho < r_funnel * 1.6 {
                    let radial_prof = (-((rho / r_funnel).powi(2)) * 2.2).exp();
                    let axial_prof = ((az - r_horizon * 1.15) / (2.2 * mass)).clamp(0.0, 1.0)
                        * (-az / (14.0 * mass)).exp();
                    let helix = 0.72
                        + 0.28 * (3.0 * state.phi - 0.65 * z / mass + 0.6 * p.disk_phase).sin();
                    // Jet plasma flows outward along sign(z)*z_hat at v_jet ~ 0.65 c
                    let v_jet = 0.65;
                    let dz_step = next.r * next.mu - state.r * state.mu;
                    let ds_step = ((next.r - state.r).powi(2) + (state.r * (next.mu - state.mu)).powi(2))
                        .sqrt()
                        .max(1e-6);
                    // Backward ray moving opposite to jet flow sees approaching (blueshifted) jet
                    let cos_jet = (-dz_step / ds_step) * z.signum();
                    let doppler_jet = (1.0 / (1.0 - v_jet * cos_jet).max(0.25)).clamp(0.35, 2.4);
                    let ds_vol = (state.r * state.r * h / mass).clamp(0.0, 0.4);
                    let emiss = p.jet_intensity * radial_prof * axial_prof * helix * doppler_jet.powf(2.2) * ds_vol * 0.55;
                    accum[0] += transmittance * emiss * 0.48;
                    accum[1] += transmittance * emiss * 0.72;
                    accum[2] += transmittance * emiss * 1.35;
                    transmittance *= 1.0 - (emiss * 0.12).clamp(0.0, 0.25);
                }
            }
        }

        // Volumetric thick accretion torus (Polish doughnut) when disk_thickness > 0
        if p.show_disk && p.disk_thickness > 0.0 {
            let sin_th = (1.0 - state.mu * state.mu).max(0.0).sqrt();
            let r_cyl = state.r * sin_th;
            let y_cyl = state.r * state.mu;
            if r_cyl >= p.disk_inner && r_cyl <= p.disk_outer {
                let u = (r_cyl - p.disk_inner) / (p.disk_outer - p.disk_inner);
                let half_h = p.disk_thickness * (p.disk_outer - p.disk_inner) * (u * (1.0 - u)).max(0.0).sqrt();
                if half_h > 1e-4 && y_cyl.abs() < half_h {
                    let v_prof = (1.0 - (y_cyl / half_h).powi(2)).max(0.0);
                    let sqrt_m = mass.sqrt();
                    let r_32 = r_cyl * r_cyl.sqrt();
                    let denom_omega = r_32 + a * sqrt_m;
                    let omega_k = sqrt_m / denom_omega;
                    let metric_norm = r_cyl * r_cyl * r_cyl - 3.0 * mass * r_cyl * r_cyl + 2.0 * a * sqrt_m * r_32;
                    let g_factor = if metric_norm > 1e-6 {
                        let u_t = denom_omega / metric_norm.sqrt();
                        (1.0 / (u_t * (1.0 - omega_k * l)).max(0.05)).clamp(0.20, 2.8)
                    } else {
                        0.5
                    };
                    if first_g_factor == 0.0 {
                        first_g_factor = g_factor;
                    }
                    let ds_vol = (state.r * state.r * h / mass).clamp(0.0, 0.35);
                    let phi_rot = state.phi - omega_k * p.disk_phase;
                    let turb = 0.78 + 0.22 * (r_cyl * 2.2 + phi_rot * 2.0).sin();
                    let bright = v_prof * turb * (p.disk_inner / r_cyl).powf(1.5) * g_factor.powf(2.6) * ds_vol * 0.95;
                    let temp = (0.48 + 0.62 * (1.0 - u)) * g_factor.powf(0.75);
                    let rgb = blackbody_rgb(temp, bright);
                    accum[0] += transmittance * rgb[0];
                    accum[1] += transmittance * rgb[1];
                    accum[2] += transmittance * rgb[2];
                    transmittance *= 1.0 - (v_prof * ds_vol * 0.45).clamp(0.0, 0.55);
                    if transmittance < 0.02 {
                        break;
                    }
                }
            }
        }

        // Thin equatorial plane crossing (mu = cos(theta) = 0) when disk_thickness == 0
        let d0 = state.mu;
        let d1 = next.mu;
        if p.show_disk && p.disk_thickness <= 0.0 && ((d0 > 0.0 && d1 <= 0.0) || (d0 < 0.0 && d1 >= 0.0)) {
            let frac = d0.abs() / (d0.abs() + d1.abs() + 1e-12);
            let r_hit = state.r + frac * (next.r - state.r);
            let phi_hit = state.phi + frac * (next.phi - state.phi);

            if r_hit >= p.disk_inner && r_hit <= p.disk_outer {
                let u = (r_hit - p.disk_inner) / (p.disk_outer - p.disk_inner);
                let inner_fade = (u * 16.0).clamp(0.0, 1.0);
                let outer_fade = ((1.0 - u) * 3.0).clamp(0.0, 1.0);
                let radial = inner_fade * outer_fade * (p.disk_inner / r_hit).powf(1.65);

                let sqrt_m = mass.sqrt();
                let r_32 = r_hit * r_hit.sqrt();
                let denom_omega = r_32 + a * sqrt_m;
                let omega_k = sqrt_m / denom_omega;
                let metric_norm = r_hit * r_hit * r_hit - 3.0 * mass * r_hit * r_hit
                    + 2.0 * a * sqrt_m * r_32;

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
                if first_g_factor == 0.0 {
                    first_g_factor = g_factor;
                }

                let mut brightness = radial * rings * g_factor.powf(2.7) * 1.45;
                let mut temp_norm = (0.48 + 0.65 * (1.0 - u)) * g_factor.powf(0.75);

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

    // Diagnostic false-color render modes
    match p.render_mode {
        RenderMode::Redshift => {
            if first_g_factor > 0.0 {
                return (captured, colormap_redshift(first_g_factor));
            } else if captured {
                return (true, [0.0, 0.0, 0.0]);
            } else {
                return (false, [0.04, 0.05, 0.09]);
            }
        }
        RenderMode::WindingNumber => {
            if captured {
                return (true, [0.0, 0.0, 0.0]);
            }
            // Number of half-orbits around the black hole beyond a straight line (~1.0)
            let half_orbits = (total_dphi / PI - 0.85).max(0.0);
            let norm = (half_orbits / 2.2).clamp(0.0, 1.0);
            return (false, colormap_plasma(norm));
        }
        RenderMode::TimeDelay => {
            if captured {
                return (true, [0.0, 0.0, 0.0]);
            }
            let baseline = 2.0 * r_escape;
            let excess = ((total_path - baseline) / (2.5 * r_escape)).clamp(0.0, 1.0);
            return (false, colormap_plasma(excess));
        }
        RenderMode::Realistic => {}
    }

    if !captured && transmittance > 0.02 {
        let theta_final = state.mu.clamp(-1.0, 1.0).acos();
        let bg = match bg_tex {
            Some(tex) => tex.sample_equirectangular(theta_final, state.phi),
            None => sample_starfield_spherical(theta_final, state.phi),
        };
        let boost = if p.free_fall { local_e.powf(-1.2).clamp(0.3, 2.5) } else { 1.0 };
        accum[0] += transmittance * bg[0] * boost;
        accum[1] += transmittance * bg[1] * boost;
        accum[2] += transmittance * bg[2] * boost;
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

/// Computes Bardeen's exact analytical Kerr black hole shadow contour `(alpha, beta)`
/// in the observer's sky plane for mass `mass`, dimensionless spin `spin_dimless`, and
/// observer inclination `inclination_deg` above the equatorial plane.
/// Returns a closed polygon `[alpha0, beta0, alpha1, beta1, ...]`.
pub fn compute_kerr_shadow_curve(
    mass: f64,
    spin_dimless: f64,
    inclination_deg: f64,
    n_samples: usize,
) -> Vec<f64> {
    let n = n_samples.max(32);
    let a = spin_dimless * mass;
    if a.abs() < 1e-6 * mass {
        // Exact Schwarzschild shadow circle of radius 3*sqrt(3)*M
        let r_crit = 3.0 * 3.0_f64.sqrt() * mass;
        let mut pts = Vec::with_capacity((n + 1) * 2);
        for i in 0..=n {
            let ang = 2.0 * PI * (i as f64) / (n as f64);
            pts.push(r_crit * ang.cos());
            pts.push(r_crit * ang.sin());
        }
        return pts;
    }

    let props = compute_black_hole_properties(mass, spin_dimless).expect("valid Kerr params");
    let theta0 = (0.5 * PI - inclination_deg.clamp(-88.0, 88.0).to_radians()).clamp(0.03, PI - 0.03);
    let sin0 = theta0.sin();
    let cos0 = theta0.cos();
    let cot0 = cos0 / sin0;

    let r_min = props.prograde_photon_orbit;
    let r_max = props.retrograde_photon_orbit;
    let a2 = a * a;

    let mut upper = Vec::with_capacity(n);
    for i in 0..=n {
        let t = (i as f64) / (n as f64);
        // Cosine spacing clusters points smoothly near the horizontal endpoints where beta -> 0
        let r = r_min + 0.5 * (1.0 - (PI * t).cos()) * (r_max - r_min);
        let rm = r - mass;
        if rm.abs() < 1e-9 {
            continue;
        }
        let xi = -(r * r * (r - 3.0 * mass) + a2 * (r + mass)) / (a * rm);
        let eta = -(r * r * r * (r * (r - 3.0 * mass).powi(2) - 4.0 * a2 * mass)) / (a2 * rm * rm);
        let beta_sq = eta + a2 * cos0 * cos0 - xi * xi * cot0 * cot0;
        if beta_sq >= 0.0 {
            let alpha = -xi / sin0;
            let beta = beta_sq.sqrt();
            upper.push((alpha, beta));
        }
    }

    let mut pts = Vec::with_capacity((upper.len() * 2 + 2) * 2);
    for &(al, be) in &upper {
        pts.push(al);
        pts.push(be);
    }
    for &(al, be) in upper.iter().rev() {
        pts.push(al);
        pts.push(-be);
    }
    if let Some(&(al, be)) = upper.first() {
        pts.push(al);
        pts.push(be);
    }
    pts
}

/// Integrates an exact 3D Kerr timelike (massive-particle) geodesic in Boyer-Lindquist
/// coordinates using the singularity-free Mino-time Hamiltonian `(r, mu = cos(theta), phi, pr, vmu)`.
/// Starts at `(r0, theta0, 0)` with local ZAMO spatial velocity `(vr0, vtheta0, vphi0)` (in units of `c`).
/// Returns flat Cartesian `[x0, y0, z0, x1, y1, z1, ...]` coordinates.
pub fn trace_kerr_orbit_3d(
    mass: f64,
    spin_dimless: f64,
    r0: f64,
    theta0: f64,
    vr0: f64,
    vtheta0: f64,
    vphi0: f64,
    max_steps: usize,
    base_step: f64,
) -> Vec<f64> {
    let a = spin_dimless * mass;
    let a2 = a * a;
    let props = compute_black_hole_properties(mass, spin_dimless).expect("valid Kerr params");
    let r_horizon = props.outer_horizon;
    let r_escape = (r0 * 5.0).max(120.0 * mass);

    let sin0 = theta0.sin().max(1e-5);
    let cos0 = theta0.cos();
    let r2 = r0 * r0;
    let sigma0 = r2 + a2 * cos0 * cos0;
    let delta0 = r2 - 2.0 * mass * r0 + a2;
    let big_a0 = (r2 + a2) * (r2 + a2) - a2 * delta0 * sin0 * sin0;
    let omega0 = 2.0 * mass * a * r0 / big_a0;
    let alpha0 = (sigma0 * delta0 / big_a0).sqrt();

    let v2 = (vr0 * vr0 + vtheta0 * vtheta0 + vphi0 * vphi0).min(0.95);
    let gamma = (1.0 - v2).sqrt().recip();

    // Covariant 4-momentum of a unit-rest-mass particle in Boyer-Lindquist coordinates
    let pr0 = gamma * (sigma0 / delta0).sqrt() * vr0;
    let ptheta0 = gamma * sigma0.sqrt() * vtheta0;
    let l = gamma * (big_a0 / sigma0).sqrt() * sin0 * vphi0;
    let e = alpha0 * gamma + omega0 * l;
    let q = ptheta0 * ptheta0 + cos0 * cos0 * ((l * l) / (sin0 * sin0) + a2 * (1.0 - e * e));

    let mut state = KerrState {
        r: r0,
        mu: cos0,
        phi: 0.0,
        pr: pr0,
        vmu: -sin0 * ptheta0,
    };

    let timelike_derivs = |s: KerrState| -> KerrState {
        let r = s.r;
        let rr = r * r;
        let delta = (rr - 2.0 * mass * r + a2).max(1e-9);
        let p_term = (rr + a2) * e - a * l;
        let sin2 = (1.0 - s.mu * s.mu).max(1e-6);

        let dr = delta * s.pr;
        let dmu = s.vmu;
        let dphi = (a * p_term) / delta + l / sin2 - a * e;
        let dpr = -(r - mass) * s.pr * s.pr
            + (2.0 * r * e * p_term * delta - (r - mass) * p_term * p_term) / (delta * delta)
            - r;
        let c_mass = a2 * (1.0 - e * e);
        let dvmu = -(q + l * l + c_mass) * s.mu - 2.0 * c_mass * s.mu * s.mu * s.mu;

        KerrState {
            r: dr,
            mu: dmu,
            phi: dphi,
            pr: dpr,
            vmu: dvmu,
        }
    };

    let push_xyz = |out: &mut Vec<f64>, s: KerrState| {
        let rho = (s.r * s.r + a2).sqrt() * (1.0 - s.mu * s.mu).max(0.0).sqrt();
        out.push(rho * s.phi.cos());
        out.push(rho * s.phi.sin());
        out.push(s.r * s.mu);
    };

    let mut pts = Vec::with_capacity((max_steps.min(8192) + 1) * 3);
    push_xyz(&mut pts, state);

    for _ in 0..max_steps {
        if !state.r.is_finite() || !state.mu.is_finite() || state.r <= r_horizon * 1.02 {
            break;
        }
        if state.r > r_escape && state.pr > 0.0 {
            break;
        }
        let h = (base_step / (state.r * state.r).max(mass * mass)).clamp(0.0005, 0.03);
        let k1 = timelike_derivs(state);
        let k2 = timelike_derivs(add_scaled(state, k1, 0.5 * h));
        let k3 = timelike_derivs(add_scaled(state, k2, 0.5 * h));
        let k4 = timelike_derivs(add_scaled(state, k3, h));
        state = KerrState {
            r: state.r + (h / 6.0) * (k1.r + 2.0 * k2.r + 2.0 * k3.r + k4.r),
            mu: (state.mu + (h / 6.0) * (k1.mu + 2.0 * k2.mu + 2.0 * k3.mu + k4.mu))
                .clamp(-1.0, 1.0),
            phi: state.phi + (h / 6.0) * (k1.phi + 2.0 * k2.phi + 2.0 * k3.phi + k4.phi),
            pr: state.pr + (h / 6.0) * (k1.pr + 2.0 * k2.pr + 2.0 * k3.pr + k4.pr),
            vmu: state.vmu + (h / 6.0) * (k1.vmu + 2.0 * k2.vmu + 2.0 * k3.vmu + k4.vmu),
        };
        push_xyz(&mut pts, state);
    }

    pts
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn kerr_null_hamiltonian_conserved() {
        let mass = 1.0;
        let a = 0.95;
        let (mut state, l, q, _) = init_zamo_ray(20.0, 1.3, mass, a, 0.25, 0.12, false);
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
            jet_intensity: 0.0,
            free_fall: false,
            disk_thickness: 0.0,
            render_mode: RenderMode::Realistic,
        };
        let r_horizon = compute_black_hole_properties(1.0, 0.98).unwrap().outer_horizon;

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
        assert!(center > 0.05, "expected Kerr shadow shifted to +px, got center={}", center);
    }

    #[test]
    fn kerr_shadow_curve_and_3d_orbit_work() {
        let curve = compute_kerr_shadow_curve(1.0, 0.98, 0.0, 64);
        assert!(curve.len() >= 100);
        // Analytical D-shaped Kerr shadow center must be shifted positive (rightward)
        let mut min_a = f64::INFINITY;
        let mut max_a = f64::NEG_INFINITY;
        for i in 0..(curve.len() / 2) {
            min_a = min_a.min(curve[2 * i]);
            max_a = max_a.max(curve[2 * i]);
        }
        assert!(0.5 * (min_a + max_a) > 1.5, "expected positive shadow shift");

        let orb = trace_kerr_orbit_3d(1.0, 0.9, 12.0, 1.1, 0.0, 0.05, 0.28, 300, 0.25);
        assert!(orb.len() >= 600 && orb.iter().all(|&v| v.is_finite()));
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
            jet_intensity: 1.0,
            free_fall: true,
            disk_thickness: 0.2,
            render_mode: RenderMode::Realistic,
        };
        let buf = render_kerr_black_hole_image(&p, None);
        assert_eq!(buf.len(), 32 * 24 * 3);
        assert!(buf.iter().all(|&v| v.is_finite() && (0.0..=1.0).contains(&v)));
    }
}
