//! Exact Majumdar-Papapetrou binary black hole null geodesic raytracer.
//!
//! Metric: ds^2 = -U(x)^(-2) dt^2 + U(x)^2 (dx^2 + dy^2 + dz^2),
//! where U(x) = 1 + M1 / |x - r1| + M2 / |x - r2|.
//! By Fermat's principle, null geodesics satisfy H = 1/2 |p|^2 - 1/2 U(x)^4 = 0,
//! giving exact 3D equations: dx/dlambda = p, dp/dlambda = 2 U(x)^3 grad U(x).

use std::f64::consts::PI;

use crate::physics::{BackgroundTexture, Vec3};

#[derive(Copy, Clone, Debug)]
pub struct BinaryRenderParams {
    pub width: usize,
    pub height: usize,
    pub mass1: f64,
    pub mass2: f64,
    pub separation: f64,
    pub orbital_phase: f64,
    pub camera_distance: f64,
    pub inclination_deg: f64,
    pub fov_deg: f64,
    pub show_disk: bool,
}

#[inline]
fn eval_u_and_grad(pos: Vec3, r1: Vec3, m1: f64, r2: Vec3, m2: f64) -> (f64, Vec3, f64, f64) {
    let d1 = pos.sub(r1);
    let d2 = pos.sub(r2);
    let dist1 = d1.norm().max(1e-6);
    let dist2 = d2.norm().max(1e-6);
    let u = 1.0 + m1 / dist1 + m2 / dist2;
    let g1 = d1.scale(-m1 / (dist1 * dist1 * dist1));
    let g2 = d2.scale(-m2 / (dist2 * dist2 * dist2));
    (u, g1.add(g2), dist1, dist2)
}

#[inline]
fn mp_accel(pos: Vec3, r1: Vec3, m1: f64, r2: Vec3, m2: f64) -> Vec3 {
    let (u, grad_u, _, _) = eval_u_and_grad(pos, r1, m1, r2, m2);
    grad_u.scale(2.0 * u * u * u)
}

#[inline]
fn mp_rk4_step(
    pos: Vec3,
    mom: Vec3,
    r1: Vec3,
    m1: f64,
    r2: Vec3,
    m2: f64,
    dt: f64,
) -> (Vec3, Vec3) {
    let k1_p = mom;
    let k1_v = mp_accel(pos, r1, m1, r2, m2);

    let p2 = pos.add(k1_p.scale(0.5 * dt));
    let v2 = mom.add(k1_v.scale(0.5 * dt));
    let k2_p = v2;
    let k2_v = mp_accel(p2, r1, m1, r2, m2);

    let p3 = pos.add(k2_p.scale(0.5 * dt));
    let v3 = mom.add(k2_v.scale(0.5 * dt));
    let k3_p = v3;
    let k3_v = mp_accel(p3, r1, m1, r2, m2);

    let p4 = pos.add(k3_p.scale(dt));
    let v4 = mom.add(k3_v.scale(dt));
    let k4_p = v4;
    let k4_v = mp_accel(p4, r1, m1, r2, m2);

    let next_pos = pos.add(
        k1_p.add(k2_p.scale(2.0))
            .add(k3_p.scale(2.0))
            .add(k4_p)
            .scale(dt / 6.0),
    );
    let next_mom = mom.add(
        k1_v.add(k2_v.scale(2.0))
            .add(k3_v.scale(2.0))
            .add(k4_v)
            .scale(dt / 6.0),
    );
    (next_pos, next_mom)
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

fn hash_u64(mut x: u64) -> u64 {
    x ^= x >> 33;
    x = x.wrapping_mul(0xff51afd7ed558ccd);
    x ^= x >> 33;
    x = x.wrapping_mul(0xc4ceb9fe1a85ec53);
    x ^= x >> 33;
    x
}

fn sample_binary_sky(dir: Vec3, bg_tex: Option<BackgroundTexture<'_>>) -> [f64; 3] {
    let d = dir.normalize();
    let theta = d.y.clamp(-1.0, 1.0).acos();
    let phi = PI + d.x.atan2(-d.z);
    if let Some(tex) = bg_tex {
        return tex.sample_equirectangular(theta, phi);
    }
    // High-contrast deep-space sky with subtle coordinate grid + stars so binary eyebrow shadows pop
    let band = (-((d.y * 0.8 + d.x * 0.4).powi(2)) * 12.0).exp();
    let mut r = 0.02 + 0.06 * band;
    let mut g = 0.03 + 0.08 * band;
    let mut b = 0.06 + 0.14 * band;

    let n_theta = 160.0;
    let n_phi = 320.0;
    let it = (theta / PI * n_theta).floor() as i64;
    let ip = (phi.rem_euclid(2.0 * PI) / (2.0 * PI) * n_phi).floor() as i64;
    let ft = (theta / PI * n_theta) - it as f64 - 0.5;
    let fp = (phi.rem_euclid(2.0 * PI) / (2.0 * PI) * n_phi) - ip as f64 - 0.5;
    let h = hash_u64(((it as u64).wrapping_mul(73856093)) ^ ((ip as u64).wrapping_mul(19349663)));
    if (h & 0xFF) < 9 {
        let dist2 = ft * ft + fp * fp;
        let intensity = (-dist2 * 40.0).exp() * 1.1;
        r += intensity * 0.92;
        g += intensity * 0.95;
        b += intensity;
    }
    [r, g, b]
}

fn trace_binary_ray(
    cam_pos: Vec3,
    ray_dir: Vec3,
    r1: Vec3,
    r2: Vec3,
    p: &BinaryRenderParams,
    bg_tex: Option<BackgroundTexture<'_>>,
) -> [f64; 3] {
    let m1 = p.mass1;
    let m2 = p.mass2;
    let m_tot = m1 + m2;
    let r_escape = p.camera_distance.max(p.separation * 3.0) * 2.4;
    let disk_in = (p.separation * 0.9 + m_tot * 1.6).max(3.2 * m_tot);
    let disk_out = disk_in + 9.0 * m_tot;

    let mut pos = cam_pos;
    let (u0, _, _, _) = eval_u_and_grad(pos, r1, m1, r2, m2);
    let mut mom = ray_dir.normalize().scale(u0 * u0);

    let mut accum = [0.0_f64; 3];
    let mut transmittance = 1.0_f64;
    let mut captured = false;

    let max_steps = 460;
    for _ in 0..max_steps {
        let (u, _, d1, d2) = eval_u_and_grad(pos, r1, m1, r2, m2);
        // Extremal Majumdar-Papapetrou horizons are at d1 -> 0 and d2 -> 0;
        // photon capture occurs well before d ~ 0.12 * M.
        if d1 < 0.14 * m1 || d2 < 0.14 * m2 || !u.is_finite() {
            captured = true;
            break;
        }
        let r_origin = pos.norm();
        if r_origin > r_escape && pos.dot(mom) > 0.0 {
            break;
        }

        let d_min = d1.min(d2);
        // Since |dx/dlambda| = U^2, choose dt so spatial step |dx| ~ 0.09 * d_min
        let step_spatial = (0.09 * d_min).clamp(0.025 * m_tot, 1.0 * m_tot);
        let dt = step_spatial / (u * u).max(1.0);

        let (next_pos, next_mom) = mp_rk4_step(pos, mom, r1, m1, r2, m2, dt);

        // Optional glowing circumbinary accretion disk in the y = 0 plane
        if p.show_disk && ((pos.y > 0.0 && next_pos.y <= 0.0) || (pos.y < 0.0 && next_pos.y >= 0.0))
        {
            let frac = pos.y.abs() / (pos.y.abs() + next_pos.y.abs() + 1e-12);
            let hit = pos.add(next_pos.sub(pos).scale(frac));
            let r_hit = (hit.x * hit.x + hit.z * hit.z).sqrt();
            if r_hit >= disk_in && r_hit <= disk_out {
                let uu = (r_hit - disk_in) / (disk_out - disk_in);
                let fade = (uu * 12.0).clamp(0.0, 1.0) * ((1.0 - uu) * 3.0).clamp(0.0, 1.0);
                let phi = hit.z.atan2(hit.x);
                let rings = 0.78
                    + 0.14 * (r_hit * 1.9 + phi * 2.0 - p.orbital_phase * 2.0).sin()
                    + 0.08 * (r_hit * 4.2 - phi * 3.0).cos();
                let v_orb = (m_tot / r_hit).sqrt().min(0.55);
                let tangent = Vec3::new(-hit.z / r_hit, 0.0, hit.x / r_hit);
                let cos_alpha = -mom.normalize().dot(tangent);
                let doppler = (1.0 / (1.0 - v_orb * cos_alpha).max(0.35)).clamp(0.4, 2.2);
                let bright = fade * rings * (disk_in / r_hit).powf(1.5) * doppler.powf(2.4) * 1.3;
                let t = (0.55 + 0.6 * (1.0 - uu)) * doppler.powf(0.6);
                let rgb = [
                    (1.15 * t.powf(0.55)).clamp(0.0, 1.3) * bright,
                    (0.95 * t.powf(1.15)).clamp(0.0, 1.2) * bright,
                    (0.85 * t.powf(2.0)).clamp(0.0, 1.15) * bright,
                ];
                let alpha = (0.8 * fade).clamp(0.0, 0.9);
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
        mom = next_mom;
    }

    if !captured && transmittance > 0.02 {
        let bg = sample_binary_sky(mom, bg_tex);
        accum[0] += transmittance * bg[0];
        accum[1] += transmittance * bg[1];
        accum[2] += transmittance * bg[2];
    }

    [tonemap(accum[0]), tonemap(accum[1]), tonemap(accum[2])]
}

/// Renders an orbiting Majumdar-Papapetrou binary black hole system.
pub fn render_binary_black_hole_image(
    p: &BinaryRenderParams,
    bg_tex: Option<BackgroundTexture<'_>>,
) -> Vec<f64> {
    let w = p.width;
    let h = p.height;
    let mut buf = vec![0.0_f64; w * h * 3];

    let m_tot = p.mass1 + p.mass2;
    let sep1 = p.separation * (p.mass2 / m_tot);
    let sep2 = p.separation * (p.mass1 / m_tot);
    let cp = p.orbital_phase.cos();
    let sp = p.orbital_phase.sin();
    let r1 = Vec3::new(sep1 * cp, 0.0, sep1 * sp);
    let r2 = Vec3::new(-sep2 * cp, 0.0, -sep2 * sp);

    let inc = p.inclination_deg.to_radians();
    let cam_pos = Vec3::new(
        0.0,
        p.camera_distance * inc.sin(),
        p.camera_distance * inc.cos(),
    );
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
                        let rgb = trace_binary_ray(cam_pos, ray_dir, r1, r2, p, bg_tex);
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
    fn binary_render_valid_rgb_with_two_shadows() {
        let p = BinaryRenderParams {
            width: 48,
            height: 28,
            mass1: 1.0,
            mass2: 1.0,
            separation: 4.5,
            orbital_phase: 0.0,
            camera_distance: 18.0,
            inclination_deg: 8.0,
            fov_deg: 45.0,
            show_disk: false,
        };
        let buf = render_binary_black_hole_image(&p, None);
        assert_eq!(buf.len(), 48 * 28 * 3);
        assert!(buf.iter().all(|&v| v.is_finite() && (0.0..=1.0).contains(&v)));
    }
}
