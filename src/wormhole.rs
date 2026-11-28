//! Exact Ellis (Morris-Thorne) traversable wormhole null geodesic raytracer.
//!
//! Metric in proper radial coordinate `l in (-infinity, +infinity)`:
//!   `ds^2 = -dt^2 + dl^2 + r(l)^2 (dtheta^2 + sin^2(theta) dphi^2)`
//! where `r(l) = sqrt(b0^2 + l^2)` and `b0 > 0` is the throat radius.
//! Regions `l > 0` and `l < 0` are two distinct asymptotically flat universes connected at `l = 0`.

use std::f64::consts::PI;

use crate::physics::{BackgroundTexture, Vec3};

#[derive(Copy, Clone, Debug)]
pub struct WormholeRenderParams {
    pub width: usize,
    pub height: usize,
    pub throat_radius: f64,
    pub camera_l: f64,
    pub yaw_deg: f64,
    pub pitch_deg: f64,
    pub fov_deg: f64,
    pub equirectangular: bool,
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

/// Cool blue-white deep-space starfield for Universe A (`l > 0`).
fn sample_universe_a(theta: f64, phi: f64) -> [f64; 3] {
    let dir = Vec3::new(
        theta.sin() * phi.cos(),
        theta.sin() * phi.sin(),
        theta.cos(),
    );
    let band = (-((dir.z * 0.85 + dir.x * 0.35).powi(2)) * 16.0).exp();
    let swirl = 0.5 + 0.5 * (4.0 * phi + 3.0 * dir.z).sin();
    let mut r = 0.012 + 0.025 * band * (0.7 + 0.3 * swirl);
    let mut g = 0.018 + 0.038 * band * (0.7 + 0.3 * swirl);
    let mut b = 0.038 + 0.075 * band * (0.7 + 0.3 * swirl);

    let phi_w = phi.rem_euclid(2.0 * PI);
    let it = (theta / PI * 180.0).floor() as i64;
    let ip = (phi_w / (2.0 * PI) * 360.0).floor() as i64;
    let ft = (theta / PI * 180.0) - it as f64 - 0.5;
    let fp = (phi_w / (2.0 * PI) * 360.0) - ip as f64 - 0.5;
    let h = hash_u64(((it as u64).wrapping_mul(73856093)) ^ ((ip as u64).wrapping_mul(19349663)));
    if (h & 0xFF) < 7 {
        let jx = (((h >> 8) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let jy = (((h >> 16) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let d2 = (ft - jx).powi(2) + (fp - jy).powi(2);
        let intensity = (-d2 * 45.0).exp() * (0.5 + 0.5 * (((h >> 24) & 0xFF) as f64 / 255.0));
        r += intensity * 0.85;
        g += intensity * 0.94;
        b += intensity * 1.10;
    }
    [r, g, b]
}

/// Warm amber-gold & crimson nebula sky for Universe B (`l < 0`), providing clear
/// visual contrast with Universe A when looking through or traveling across the throat.
fn sample_universe_b(theta: f64, phi: f64) -> [f64; 3] {
    let dir = Vec3::new(
        theta.sin() * phi.cos(),
        theta.sin() * phi.sin(),
        theta.cos(),
    );
    let ribbon1 = (-((dir.z * 0.72 - dir.y * 0.52 + 0.12 * (3.0 * phi).sin()).powi(2)) * 9.0).exp();
    let ribbon2 = (-((dir.x * 0.65 + dir.z * 0.45 - 0.15 * (2.0 * phi).cos()).powi(2)) * 14.0).exp();
    let clouds = 0.65 + 0.35 * (5.0 * phi - 4.0 * dir.z).cos() * (3.0 * dir.x + 2.0 * dir.y).sin();

    let mut r = 0.045 + (0.48 * ribbon1 + 0.24 * ribbon2) * clouds;
    let mut g = 0.022 + (0.20 * ribbon1 + 0.14 * ribbon2) * clouds;
    let mut b = 0.032 + (0.06 * ribbon1 + 0.22 * ribbon2) * clouds;

    // Subtle celestial coordinate arcs in Universe B to emphasize spatial warping at the throat
    let lat_deg = (theta * 180.0 / PI - 90.0).rem_euclid(15.0);
    let lon_deg = (phi.rem_euclid(2.0 * PI) * 180.0 / PI).rem_euclid(15.0);
    if lat_deg < 0.55 || lon_deg < 0.55 {
        r += 0.12;
        g += 0.07;
        b += 0.03;
    }

    let phi_w = phi.rem_euclid(2.0 * PI);
    let it = (theta / PI * 180.0).floor() as i64;
    let ip = (phi_w / (2.0 * PI) * 360.0).floor() as i64;
    let ft = (theta / PI * 180.0) - it as f64 - 0.5;
    let fp = (phi_w / (2.0 * PI) * 360.0) - ip as f64 - 0.5;
    let h = hash_u64(((it as u64).wrapping_mul(83492791)) ^ ((ip as u64).wrapping_mul(2971215073)));
    if (h & 0xFF) < 7 {
        let jx = (((h >> 8) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let jy = (((h >> 16) & 0xFF) as f64 / 255.0 - 0.5) * 0.6;
        let d2 = (ft - jx).powi(2) + (fp - jy).powi(2);
        let intensity = (-d2 * 45.0).exp() * (0.5 + 0.5 * (((h >> 24) & 0xFF) as f64 / 255.0));
        r += intensity * 1.15;
        g += intensity * 0.90;
        b += intensity * 0.62;
    }
    [r, g, b]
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

#[inline]
fn wormhole_derivs(l: f64, pl: f64, b0_sq: f64, b_sq: f64) -> (f64, f64, f64) {
    let r2 = b0_sq + l * l;
    let dl = pl;
    let dpl = b_sq * l / (r2 * r2);
    let dpsi = 1.0 / r2; // multiply by b outside or scale by b when accumulating
    (dl, dpl, dpsi)
}

/// Integrates a single Ellis wormhole null geodesic from `l0` along local unit direction
/// `v_dir = (v_l, v_phi, v_north)` where `e_l = (1, 0, 0)`, `e_phi = (0, 1, 0)`, `e_north = (0, 0, 1)`.
/// Returns `(in_universe_b, psi, final_theta, final_phi)`.
fn trace_wormhole_ray(
    b0: f64,
    l0: f64,
    v_dir: Vec3,
    max_steps: usize,
) -> (bool, f64, f64, f64) {
    let b0_sq = b0 * b0;
    let r0 = (b0_sq + l0 * l0).sqrt();

    let v_l = v_dir.x;
    let tang = Vec3::new(0.0, v_dir.y, v_dir.z);
    let s = tang.norm();
    let u_t = if s > 1e-12 {
        tang.scale(1.0 / s)
    } else {
        Vec3::new(0.0, 1.0, 0.0)
    };
    let u_r0 = Vec3::new(1.0, 0.0, 0.0);

    let b = r0 * s;
    let b_sq = b * b;
    let mut l = l0;
    let mut pl = v_l;
    let mut psi = 0.0_f64;

    let l_escape = (l0.abs() + 18.0 * b0).max(24.0 * b0);

    for _ in 0..max_steps {
        if l > l_escape && pl > 0.0 {
            break;
        }
        if l < -l_escape && pl < 0.0 {
            break;
        }
        let r = (b0_sq + l * l).sqrt();
        let h = (0.14 * r).clamp(0.02 * b0, 1.5 * b0);

        let (k1_l, k1_pl, k1_psi) = wormhole_derivs(l, pl, b0_sq, b_sq);
        let (k2_l, k2_pl, k2_psi) =
            wormhole_derivs(l + 0.5 * h * k1_l, pl + 0.5 * h * k1_pl, b0_sq, b_sq);
        let (k3_l, k3_pl, k3_psi) =
            wormhole_derivs(l + 0.5 * h * k2_l, pl + 0.5 * h * k2_pl, b0_sq, b_sq);
        let (k4_l, k4_pl, k4_psi) = wormhole_derivs(l + h * k3_l, pl + h * k3_pl, b0_sq, b_sq);

        l += (h / 6.0) * (k1_l + 2.0 * k2_l + 2.0 * k3_l + k4_l);
        pl += (h / 6.0) * (k1_pl + 2.0 * k2_pl + 2.0 * k3_pl + k4_pl);
        psi += b * (h / 6.0) * (k1_psi + 2.0 * k2_psi + 2.0 * k3_psi + k4_psi);
    }

    let n_hat = u_r0.scale(psi.cos()).add(u_t.scale(psi.sin())).normalize();
    let theta_final = n_hat.z.clamp(-1.0, 1.0).acos();
    let phi_final = n_hat.y.atan2(n_hat.x);
    (l < 0.0, psi, theta_final, phi_final)
}

/// Renders an Ellis / Morris-Thorne traversable wormhole view with optional dual skyboxes.
pub fn render_wormhole_image(
    p: &WormholeRenderParams,
    bg_a: Option<BackgroundTexture<'_>>,
    bg_b: Option<BackgroundTexture<'_>>,
) -> Vec<f64> {
    let w = p.width;
    let h = p.height;
    let mut buf = vec![0.0_f64; w * h * 3];

    let yaw = p.yaw_deg.to_radians();
    let pitch = p.pitch_deg.clamp(-85.0, 85.0).to_radians();

    // At yaw = 0, pitch = 0, camera looks along -l (toward throat if l0 > 0, forward into Universe B if l0 <= 0)
    let fwd = Vec3::new(
        -pitch.cos() * yaw.cos(),
        pitch.cos() * yaw.sin(),
        pitch.sin(),
    )
    .normalize();
    let world_up = Vec3::new(0.0, 0.0, 1.0);
    let right = fwd.cross(world_up).normalize();
    let up = right.cross(fwd).normalize();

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
                    for x in 0..w {
                        let ndc_x = 2.0 * (x as f64 + 0.5) / w as f64 - 1.0;

                        let local_dir = if p.equirectangular {
                            let alpha = ndc_x * PI;
                            let delta = ndc_y * 0.5 * PI;
                            Vec3::new(
                                delta.cos() * alpha.sin(),
                                delta.sin(),
                                delta.cos() * alpha.cos(),
                            )
                        } else {
                            Vec3::new(
                                ndc_x * aspect * tan_half_fov,
                                ndc_y * tan_half_fov,
                                1.0,
                            )
                            .normalize()
                        };

                        let v_dir = right
                            .scale(local_dir.x)
                            .add(up.scale(local_dir.y))
                            .add(fwd.scale(local_dir.z))
                            .normalize();

                        let (in_b, psi, th, ph) =
                            trace_wormhole_ray(p.throat_radius, p.camera_l, v_dir, 460);

                        let mut rgb = if in_b {
                            match bg_b {
                                Some(tex) => tex.sample_equirectangular(th, ph),
                                None => sample_universe_b(th, ph),
                            }
                        } else {
                            match bg_a {
                                Some(tex) => tex.sample_equirectangular(th, ph),
                                None => sample_universe_a(th, ph),
                            }
                        };

                        // Delicate luminous throat shimmer for photons grazing the unstable circular orbit
                        let photon_ring = (-((psi - PI).max(0.0) * 1.4 - 2.6).powi(2) * 1.8).exp()
                            * if psi > 2.2 { 1.0 } else { 0.0 };
                        if photon_ring > 1e-3 {
                            rgb[0] += photon_ring * 0.35;
                            rgb[1] += photon_ring * 0.65;
                            rgb[2] += photon_ring * 0.95;
                        }

                        let off = (local_y * w + x) * 3;
                        chunk[off] = tonemap(rgb[0]);
                        chunk[off + 1] = tonemap(rgb[1]);
                        chunk[off + 2] = tonemap(rgb[2]);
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
    fn center_ray_crosses_throat_to_universe_b() {
        let (in_b, psi, _, _) = trace_wormhole_ray(1.5, 6.0, Vec3::new(-1.0, 0.0, 0.0), 400);
        assert!(in_b, "straight-ahead ray must pass through wormhole to Universe B");
        assert!(psi.abs() < 1e-9, "zero-impact ray should have zero deflection");

        let (in_b_wide, _, _, _) = trace_wormhole_ray(1.5, 6.0, Vec3::new(0.0, 1.0, 0.0), 400);
        assert!(!in_b_wide, "tangential ray with b > b0 must stay in Universe A");
    }

    #[test]
    fn render_wormhole_small_image_valid_rgb() {
        let p = WormholeRenderParams {
            width: 32,
            height: 24,
            throat_radius: 1.5,
            camera_l: 6.0,
            yaw_deg: 0.0,
            pitch_deg: 0.0,
            fov_deg: 55.0,
            equirectangular: false,
        };
        let buf = render_wormhole_image(&p, None, None);
        assert_eq!(buf.len(), 32 * 24 * 3);
        assert!(buf.iter().all(|&v| v.is_finite() && (0.0..=1.0).contains(&v)));
    }
}
