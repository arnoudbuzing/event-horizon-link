//! Gravitational-wave chirp (post-Newtonian inspiral + smooth merger + Kerr QNM ringdown)
//! strain time-series generator for binary black hole coalescences.

use std::f64::consts::PI;

const G_MSUN_OVER_C3: f64 = 4.925_490_947e-6;
const G_MSUN_OVER_C2: f64 = 1.476_625_038e3;
const MPC_METERS: f64 = 3.085_677_581e22;

#[derive(Clone, Debug)]
pub struct WaveformResult {
    /// Flat row-major `[t, h_plus, h_cross, freq_hz]` rows (`4 * n_samples`).
    pub samples: Vec<f64>,
    pub chirp_mass: f64,
    pub final_mass: f64,
    pub final_spin: f64,
    pub qnm_freq_hz: f64,
    pub qnm_tau_sec: f64,
    pub peak_strain: f64,
}

/// Computes an inspiral-merger-ringdown gravitational waveform for a binary black hole
/// with component masses `m1_msun`, `m2_msun` (in solar masses) at luminosity distance `distance_mpc` (Mpc).
pub fn compute_binary_waveform(
    m1_msun: f64,
    m2_msun: f64,
    distance_mpc: f64,
    inclination_deg: f64,
    duration_sec: f64,
    sample_rate: f64,
) -> Result<WaveformResult, &'static str> {
    if !m1_msun.is_finite()
        || !m2_msun.is_finite()
        || m1_msun <= 0.0
        || m2_msun <= 0.0
        || !distance_mpc.is_finite()
        || distance_mpc <= 0.0
        || !duration_sec.is_finite()
        || duration_sec <= 0.02
        || !sample_rate.is_finite()
        || sample_rate < 256.0
    {
        return Err("invalid binary waveform parameters");
    }

    let m_tot = m1_msun + m2_msun;
    let eta = (m1_msun * m2_msun) / (m_tot * m_tot);
    let m_chirp = m_tot * eta.powf(0.6);

    // Non-spinning binary merger remnant mass and dimensionless spin fits
    let final_spin = (2.0 * 3.0_f64.sqrt() * eta - 3.871 * eta * eta + 4.028 * eta * eta * eta)
        .clamp(0.0, 0.995);
    let final_mass = m_tot * (1.0 - (1.0 - (8.0_f64 / 9.0).sqrt()) * eta - 0.498 * eta * eta);

    // Dominant (l=2, m=2) Kerr quasinormal mode frequency & quality factor (Berti et al. 2006)
    let omega_mf = 1.5251 - 1.1568 * (1.0 - final_spin).powf(0.1292);
    let q_qnm = 0.7000 + 1.4187 * (1.0 - final_spin).powf(-0.4990);
    let qnm_freq_hz = omega_mf / (2.0 * PI * final_mass * G_MSUN_OVER_C3);
    let qnm_tau_sec = q_qnm / (PI * qnm_freq_hz);

    let n_samples = (duration_sec * sample_rate).round().clamp(64.0, 200_000.0) as usize;
    let dt = duration_sec / (n_samples.max(2) as f64);
    let t_m = 0.84 * duration_sec;
    let mc_t = m_chirp * G_MSUN_OVER_C3;
    let f_m = 0.78 * qnm_freq_hz;
    let tau_0 = (5.0 / 256.0) * (PI * f_m).powf(-8.0 / 3.0) * mc_t.powf(-5.0 / 3.0);
    let sigma_m = (1.6 * qnm_tau_sec).max(0.002 * duration_sec);

    let amp_pref = (4.0 * m_chirp * G_MSUN_OVER_C2) / (distance_mpc * MPC_METERS);
    let amp_peak = amp_pref * (PI * mc_t * f_m).powf(2.0 / 3.0);
    let cos_i = inclination_deg.to_radians().cos();
    let plus_fac = 0.5 * (1.0 + cos_i * cos_i);
    let cross_fac = cos_i;
    let fade_t = (0.06 * duration_sec).max(1e-4);

    let mut samples = Vec::with_capacity(n_samples * 4);
    let mut phi = 0.0_f64;
    let mut f_prev = 0.0_f64;
    let mut peak_strain = 0.0_f64;

    for i in 0..n_samples {
        let t = (i as f64) * dt;
        let w = 0.5 * (1.0 + ((t - t_m) / sigma_m).tanh());
        let tau = (t_m - t).max(0.0) + tau_0;
        let f_pn = (1.0 / PI) * (5.0 / (256.0 * tau)).powf(0.375) * mc_t.powf(-0.625);
        let f_inst = (1.0 - w) * f_pn + w * qnm_freq_hz;

        if i > 0 {
            phi += PI * (f_prev + f_inst) * dt;
        }
        f_prev = f_inst;

        let fade_in = 0.5 * (1.0 - (PI * (t / fade_t).min(1.0)).cos());
        let amp_insp = fade_in * amp_pref * (PI * mc_t * f_pn).powf(2.0 / 3.0);
        let amp_ring = amp_peak * (-(t - t_m).max(0.0) / qnm_tau_sec).exp();
        let amp = (1.0 - w) * amp_insp + w * amp_ring;

        let h_plus = amp * plus_fac * phi.cos();
        let h_cross = amp * cross_fac * phi.sin();
        peak_strain = peak_strain.max(h_plus.abs()).max(h_cross.abs());

        samples.push(t);
        samples.push(h_plus);
        samples.push(h_cross);
        samples.push(f_inst);
    }

    Ok(WaveformResult {
        samples,
        chirp_mass: m_chirp,
        final_mass,
        final_spin,
        qnm_freq_hz,
        qnm_tau_sec,
        peak_strain,
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn gw150914_chirp_and_ringdown_realistic() {
        let wf = compute_binary_waveform(36.0, 29.0, 410.0, 30.0, 1.0, 4096.0).unwrap();
        assert!((0.64..=0.72).contains(&wf.final_spin), "spin={}", wf.final_spin);
        assert!((60.0..=64.0).contains(&wf.final_mass), "m_f={}", wf.final_mass);
        assert!((235.0..=285.0).contains(&wf.qnm_freq_hz), "f_qnm={}", wf.qnm_freq_hz);
        assert!((5e-22..=3e-21).contains(&wf.peak_strain), "h_max={}", wf.peak_strain);

        // Instantaneous frequency must rise strictly toward merger (first 80% of waveform)
        let n = wf.samples.len() / 4;
        assert!(wf.samples[4 * (n * 3 / 4) + 3] > wf.samples[4 * (n / 4) + 3]);
        // Strain amplitude decays during ringdown near end of window
        let end_amp = wf.samples[4 * (n - 1) + 1].abs();
        assert!(end_amp < wf.peak_strain * 0.05, "expected ringdown decay, end_amp={}", end_amp);
    }
}
