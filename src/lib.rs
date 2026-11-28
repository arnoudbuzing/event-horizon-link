//! Wolfram LibraryLink entry points for `EventHorizonLink`.

mod binary;
mod kerr;
mod library_link;
pub mod physics;
mod polarization;
mod waveform;
mod wormhole;

use binary::{render_binary_black_hole_image, BinaryRenderParams};
use kerr::{
    compute_kerr_newman_shadow_curve, compute_kerr_shadow_curve, render_kerr_black_hole_image,
    trace_kerr_orbit_3d, trace_kerr_tidal_disruption, KerrRenderParams, ProjectionMode, RenderMode,
    StereoMode,
};
use library_link::*;
use physics::{
    compute_black_hole_properties, compute_kerr_newman_properties, render_black_hole_image,
    trace_massive_orbit, trace_schwarzschild_geodesic, BackgroundTexture, RenderParams,
};
use polarization::{
    compute_kerr_line_profile, render_kerr_polarization_stokes, MagneticFieldMode,
    PolarizationRenderParams,
};
use waveform::compute_binary_waveform;
use wormhole::{render_wormhole_image, WormholeRenderParams};

#[no_mangle]
pub extern "C" fn WolframLibrary_getVersion() -> mint {
    WOLFRAM_LIBRARY_VERSION
}

#[no_mangle]
pub extern "C" fn WolframLibrary_initialize(_lib_data: WolframLibraryData) -> errcode_t {
    LIBRARY_NO_ERROR
}

#[no_mangle]
pub extern "C" fn WolframLibrary_uninitialize(_lib_data: WolframLibraryData) {}

/// Returns the library version integer (for quick LibraryLink health checks).
/// Signature: `{} -> Integer`
#[no_mangle]
pub unsafe extern "C" fn eh_library_version(
    _lib_data: WolframLibraryData,
    _argc: mint,
    _args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    res.set_integer(150); // v1.5.0 -> 150
    LIBRARY_NO_ERROR
}

/// Computes Kerr/Schwarzschild black hole properties.
/// Signature: `{Real, Real} -> {Real, 1}`
/// Returns `{mass, spin, outerHorizon, innerHorizon, equatorialErgosphere,
///            progradePhotonOrbit, retrogradePhotonOrbit, progradeISCO,
///            retrogradeISCO, criticalImpactParameter}`.
#[no_mangle]
pub unsafe extern "C" fn eh_black_hole_properties(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 2 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();

    let props = match compute_black_hole_properties(mass, spin_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    let data = [
        props.mass,
        props.spin,
        props.outer_horizon,
        props.inner_horizon,
        props.equatorial_ergosphere,
        props.prograde_photon_orbit,
        props.retrograde_photon_orbit,
        props.prograde_isco,
        props.retrograde_isco,
        props.critical_impact_parameter,
    ];
    let dims = [data.len() as mint];

    match create_real_tensor(lib_data, &dims, &data) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Integrates a 2D equatorial Schwarzschild null geodesic.
/// Signature: `{Real, Real, Real, Integer, Real} -> {Real, 2}`
/// Args: `(mass, impactParameter, startX, maxSteps, baseStep)`
/// Returns an `N x 2` Real tensor of `{x, y}` coordinates.
#[no_mangle]
pub unsafe extern "C" fn eh_trace_geodesic(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 5 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let impact_param = (*args.add(1)).get_real();
    let start_x = (*args.add(2)).get_real();
    let max_steps = (*args.add(3)).get_integer();
    let base_step = (*args.add(4)).get_real();

    if !mass.is_finite() || mass <= 0.0 || max_steps <= 0 || !base_step.is_finite() || base_step <= 0.0 {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let pts = trace_schwarzschild_geodesic(
        mass,
        impact_param,
        start_x,
        max_steps as usize,
        base_step,
    );
    let n_pts = (pts.len() / 2) as mint;
    let dims = [n_pts, 2];

    match create_real_tensor(lib_data, &dims, &pts) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders a Schwarzschild black hole with a lensed relativistic accretion disk.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real} -> {Real, 3}`
/// Args: `(width, height, mass, cameraDistance, inclinationDeg, diskInner, diskOuter, fovDeg)`
/// Returns a `height x width x 3` Real tensor of RGB values in `[0, 1]`.
#[no_mangle]
pub unsafe extern "C" fn eh_render_black_hole(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 8 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let camera_distance = (*args.add(3)).get_real();
    let inclination_deg = (*args.add(4)).get_real();
    let disk_inner = (*args.add(5)).get_real();
    let disk_outer = (*args.add(6)).get_real();
    let fov_deg = (*args.add(7)).get_real();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || camera_distance <= 2.2 * mass
        || disk_inner <= 2.0 * mass
        || disk_outer <= disk_inner
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let params = RenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk: true,
        disk_phase: 0.0,
        hotspot_intensity: 0.0,
    };

    let buf = render_black_hole_image(&params, None);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders a Schwarzschild black hole with optional accretion disk and equirectangular background skybox.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Integer, {Real, 3}} -> {Real, 3}`
/// Args: `(width, height, mass, cameraDistance, inclinationDeg, diskInner, diskOuter, fovDeg, showDisk, bgTensor)`
/// Passing a `1x1x3` `bgTensor` selects the procedural starfield.
#[no_mangle]
pub unsafe extern "C" fn eh_render_black_hole_bg(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 10 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let camera_distance = (*args.add(3)).get_real();
    let inclination_deg = (*args.add(4)).get_real();
    let disk_inner = (*args.add(5)).get_real();
    let disk_outer = (*args.add(6)).get_real();
    let fov_deg = (*args.add(7)).get_real();
    let show_disk = (*args.add(8)).get_integer() != 0;
    let bg_tensor = (*args.add(9)).get_mtensor();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || camera_distance <= 2.2 * mass
        || disk_inner <= 2.0 * mass
        || disk_outer <= disk_inner
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = RenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk,
        disk_phase: 0.0,
        hotspot_intensity: 0.0,
    };

    let buf = render_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders a rotating Kerr black hole with a lensed relativistic accretion disk.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real} -> {Real, 3}`
/// Args: `(width, height, mass, spinDimless, cameraDistance, inclinationDeg, diskInner, diskOuter, fovDeg)`
/// Returns a `height x width x 3` Real tensor of RGB values in `[0, 1]`.
#[no_mangle]
pub unsafe extern "C" fn eh_render_kerr_black_hole(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 9 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let spin_dimless = (*args.add(3)).get_real();
    let camera_distance = (*args.add(4)).get_real();
    let inclination_deg = (*args.add(5)).get_real();
    let disk_inner = (*args.add(6)).get_real();
    let disk_outer = (*args.add(7)).get_real();
    let fov_deg = (*args.add(8)).get_real();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || spin_dimless.abs() >= 0.9999
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let props = match compute_black_hole_properties(mass, spin_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    if camera_distance <= props.outer_horizon * 1.2
        || disk_inner <= props.outer_horizon * 1.02
        || disk_outer <= disk_inner
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let params = KerrRenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        spin_dimless,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk: true,
        disk_phase: 0.0,
        hotspot_intensity: 0.0,
        jet_intensity: 0.0,
        free_fall: false,
        disk_thickness: 0.0,
        render_mode: RenderMode::Realistic,
        charge_dimless: 0.0,
        projection: ProjectionMode::Perspective,
        stereo_mode: StereoMode::Mono,
        stereo_baseline: 0.45,
    };

    let buf = render_kerr_black_hole_image(&params, None);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders a rotating Kerr black hole with optional accretion disk and equirectangular background skybox.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, {Real, 3}} -> {Real, 3}`
/// Args: `(width, height, mass, spinDimless, cameraDistance, inclinationDeg, diskInner, diskOuter, fovDeg, showDisk, bgTensor)`
/// Passing a `1x1x3` `bgTensor` selects the procedural starfield.
#[no_mangle]
pub unsafe extern "C" fn eh_render_kerr_black_hole_bg(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 11 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let spin_dimless = (*args.add(3)).get_real();
    let camera_distance = (*args.add(4)).get_real();
    let inclination_deg = (*args.add(5)).get_real();
    let disk_inner = (*args.add(6)).get_real();
    let disk_outer = (*args.add(7)).get_real();
    let fov_deg = (*args.add(8)).get_real();
    let show_disk = (*args.add(9)).get_integer() != 0;
    let bg_tensor = (*args.add(10)).get_mtensor();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || spin_dimless.abs() >= 0.9999
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let props = match compute_black_hole_properties(mass, spin_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    if camera_distance <= props.outer_horizon * 1.2
        || disk_inner <= props.outer_horizon * 1.02
        || disk_outer <= disk_inner
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = KerrRenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        spin_dimless,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk,
        disk_phase: 0.0,
        hotspot_intensity: 0.0,
        jet_intensity: 0.0,
        free_fall: false,
        disk_thickness: 0.0,
        render_mode: RenderMode::Realistic,
        charge_dimless: 0.0,
        projection: ProjectionMode::Perspective,
        stereo_mode: StereoMode::Mono,
        stereo_baseline: 0.45,
    };

    let buf = render_kerr_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Integrates a 2D equatorial Schwarzschild timelike (massive-particle) geodesic.
/// Signature: `{Real, Real, Real, Real, Integer, Real} -> {Real, 2}`
/// Args: `(mass, r0, vr0, vphi0, maxSteps, baseStep)`
#[no_mangle]
pub unsafe extern "C" fn eh_trace_massive_orbit(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 6 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let r0 = (*args.add(1)).get_real();
    let vr0 = (*args.add(2)).get_real();
    let vphi0 = (*args.add(3)).get_real();
    let max_steps = (*args.add(4)).get_integer();
    let base_step = (*args.add(5)).get_real();

    if !mass.is_finite()
        || mass <= 0.0
        || !r0.is_finite()
        || r0 <= 2.02 * mass
        || !vr0.is_finite()
        || !vphi0.is_finite()
        || max_steps <= 0
        || !base_step.is_finite()
        || base_step <= 0.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let pts = trace_massive_orbit(mass, r0, vr0, vphi0, max_steps as usize, base_step);
    let n_pts = (pts.len() / 2) as mint;
    let dims = [n_pts, 2];

    match create_real_tensor(lib_data, &dims, &pts) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Extended Schwarzschild raytracer with `diskPhase` and `hotSpot` parameters.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Integer, Real, Real, {Real, 3}} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_black_hole_ex(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 12 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let camera_distance = (*args.add(3)).get_real();
    let inclination_deg = (*args.add(4)).get_real();
    let disk_inner = (*args.add(5)).get_real();
    let disk_outer = (*args.add(6)).get_real();
    let fov_deg = (*args.add(7)).get_real();
    let show_disk = (*args.add(8)).get_integer() != 0;
    let disk_phase = (*args.add(9)).get_real();
    let hotspot_intensity = (*args.add(10)).get_real();
    let bg_tensor = (*args.add(11)).get_mtensor();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || camera_distance <= 2.2 * mass
        || disk_inner <= 2.0 * mass
        || disk_outer <= disk_inner
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = RenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk,
        disk_phase,
        hotspot_intensity,
    };

    let buf = render_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Extended rotating Kerr raytracer with `diskPhase` and `hotSpot` parameters.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, {Real, 3}} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_kerr_black_hole_ex(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 13 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let spin_dimless = (*args.add(3)).get_real();
    let camera_distance = (*args.add(4)).get_real();
    let inclination_deg = (*args.add(5)).get_real();
    let disk_inner = (*args.add(6)).get_real();
    let disk_outer = (*args.add(7)).get_real();
    let fov_deg = (*args.add(8)).get_real();
    let show_disk = (*args.add(9)).get_integer() != 0;
    let disk_phase = (*args.add(10)).get_real();
    let hotspot_intensity = (*args.add(11)).get_real();
    let bg_tensor = (*args.add(12)).get_mtensor();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || spin_dimless.abs() >= 0.9999
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let props = match compute_black_hole_properties(mass, spin_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    if camera_distance <= props.outer_horizon * 1.2
        || disk_inner <= props.outer_horizon * 1.02
        || disk_outer <= disk_inner
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = KerrRenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        spin_dimless,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk,
        disk_phase,
        hotspot_intensity,
        jet_intensity: 0.0,
        free_fall: false,
        disk_thickness: 0.0,
        render_mode: RenderMode::Realistic,
        charge_dimless: 0.0,
        projection: ProjectionMode::Perspective,
        stereo_mode: StereoMode::Mono,
        stereo_baseline: 0.45,
    };

    let buf = render_kerr_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Full-featured Kerr raytracer supporting jets, free-fall observer, thick torus, and diagnostic modes.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, Real, Integer, Real, Integer, {Real, 3}} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_kerr_full(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 17 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let spin_dimless = (*args.add(3)).get_real();
    let camera_distance = (*args.add(4)).get_real();
    let inclination_deg = (*args.add(5)).get_real();
    let disk_inner = (*args.add(6)).get_real();
    let disk_outer = (*args.add(7)).get_real();
    let fov_deg = (*args.add(8)).get_real();
    let show_disk = (*args.add(9)).get_integer() != 0;
    let disk_phase = (*args.add(10)).get_real();
    let hotspot_intensity = (*args.add(11)).get_real();
    let jet_intensity = (*args.add(12)).get_real();
    let free_fall = (*args.add(13)).get_integer() != 0;
    let disk_thickness = (*args.add(14)).get_real();
    let render_mode = RenderMode::from_i64((*args.add(15)).get_integer());
    let bg_tensor = (*args.add(16)).get_mtensor();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || spin_dimless.abs() >= 0.9999
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let props = match compute_black_hole_properties(mass, spin_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    if camera_distance <= props.outer_horizon * 1.05
        || disk_inner <= props.outer_horizon * 1.02
        || disk_outer <= disk_inner
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = KerrRenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        spin_dimless,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk,
        disk_phase,
        hotspot_intensity,
        jet_intensity,
        free_fall,
        disk_thickness,
        render_mode,
        charge_dimless: 0.0,
        projection: ProjectionMode::Perspective,
        stereo_mode: StereoMode::Mono,
        stereo_baseline: 0.45,
    };

    let buf = render_kerr_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Computes Bardeen's exact analytical Kerr shadow boundary `{alpha, beta}`.
/// Signature: `{Real, Real, Real, Integer} -> {Real, 2}`
#[no_mangle]
pub unsafe extern "C" fn eh_kerr_shadow_curve(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 4 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();
    let inclination_deg = (*args.add(2)).get_real();
    let n_samples = (*args.add(3)).get_integer();

    if !mass.is_finite() || mass <= 0.0 || !spin_dimless.is_finite() || spin_dimless.abs() >= 0.9999 || n_samples < 16 {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let pts = compute_kerr_shadow_curve(mass, spin_dimless, inclination_deg, n_samples as usize);
    let n_pts = (pts.len() / 2) as mint;
    let dims = [n_pts, 2];

    match create_real_tensor(lib_data, &dims, &pts) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Integrates a 3D Kerr timelike (massive-particle) orbit.
/// Signature: `{Real, Real, Real, Real, Real, Real, Real, Integer, Real} -> {Real, 2}`
#[no_mangle]
pub unsafe extern "C" fn eh_trace_kerr_orbit_3d(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 9 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();
    let r0 = (*args.add(2)).get_real();
    let theta0 = (*args.add(3)).get_real();
    let vr0 = (*args.add(4)).get_real();
    let vtheta0 = (*args.add(5)).get_real();
    let vphi0 = (*args.add(6)).get_real();
    let max_steps = (*args.add(7)).get_integer();
    let base_step = (*args.add(8)).get_real();

    if !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || spin_dimless.abs() >= 0.9999
        || !r0.is_finite()
        || r0 <= 2.1 * mass
        || max_steps <= 0
        || base_step <= 0.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let pts = trace_kerr_orbit_3d(
        mass,
        spin_dimless,
        r0,
        theta0,
        vr0,
        vtheta0,
        vphi0,
        max_steps as usize,
        base_step,
    );
    let n_pts = (pts.len() / 3) as mint;
    let dims = [n_pts, 3];

    match create_real_tensor(lib_data, &dims, &pts) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders an orbiting Majumdar-Papapetrou binary black hole system.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, {Real, 3}} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_binary_black_hole(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 11 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass1 = (*args.add(2)).get_real();
    let mass2 = (*args.add(3)).get_real();
    let separation = (*args.add(4)).get_real();
    let orbital_phase = (*args.add(5)).get_real();
    let camera_distance = (*args.add(6)).get_real();
    let inclination_deg = (*args.add(7)).get_real();
    let fov_deg = (*args.add(8)).get_real();
    let show_disk = (*args.add(9)).get_integer() != 0;
    let bg_tensor = (*args.add(10)).get_mtensor();

    if width <= 0
        || height <= 0
        || mass1 <= 0.0
        || mass2 <= 0.0
        || separation <= 0.5 * (mass1 + mass2)
        || camera_distance <= separation * 1.5
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = BinaryRenderParams {
        width: width as usize,
        height: height as usize,
        mass1,
        mass2,
        separation,
        orbital_phase,
        camera_distance,
        inclination_deg,
        fov_deg,
        show_disk,
    };

    let buf = render_binary_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Computes Kerr-Newman (spinning & charged) black hole characteristic radii.
/// Signature: `{Real, Real, Real} -> {Real, 1}`
#[no_mangle]
pub unsafe extern "C" fn eh_kerr_newman_properties(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 3 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();
    let charge_dimless = (*args.add(2)).get_real();

    let props = match compute_kerr_newman_properties(mass, spin_dimless, charge_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    let data = [
        props.mass,
        props.spin,
        props.outer_horizon,
        props.inner_horizon,
        props.equatorial_ergosphere,
        props.prograde_photon_orbit,
        props.retrograde_photon_orbit,
        props.prograde_isco,
        props.retrograde_isco,
        props.critical_impact_parameter,
    ];
    let dims = [data.len() as mint];

    match create_real_tensor(lib_data, &dims, &data) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Computes Bardeen's exact analytical Kerr-Newman shadow boundary `{alpha, beta}`.
/// Signature: `{Real, Real, Real, Real, Integer} -> {Real, 2}`
#[no_mangle]
pub unsafe extern "C" fn eh_kerr_newman_shadow_curve(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 5 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();
    let charge_dimless = (*args.add(2)).get_real();
    let inclination_deg = (*args.add(3)).get_real();
    let n_samples = (*args.add(4)).get_integer();

    if !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || !charge_dimless.is_finite()
        || spin_dimless * spin_dimless + charge_dimless * charge_dimless >= 0.9999
        || n_samples < 16
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let pts = compute_kerr_newman_shadow_curve(
        mass,
        spin_dimless,
        charge_dimless,
        inclination_deg,
        n_samples as usize,
    );
    let n_pts = (pts.len() / 2) as mint;
    let dims = [n_pts, 2];

    match create_real_tensor(lib_data, &dims, &pts) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Extended Kerr-Newman raytracer supporting charge, 360° equirectangular panorama, and stereo 3D.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, Real, Integer, Real, Integer, Integer, Integer, Real, {Real, 3}} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_kerr_v2(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 21 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let spin_dimless = (*args.add(3)).get_real();
    let charge_dimless = (*args.add(4)).get_real();
    let camera_distance = (*args.add(5)).get_real();
    let inclination_deg = (*args.add(6)).get_real();
    let disk_inner = (*args.add(7)).get_real();
    let disk_outer = (*args.add(8)).get_real();
    let fov_deg = (*args.add(9)).get_real();
    let show_disk = (*args.add(10)).get_integer() != 0;
    let disk_phase = (*args.add(11)).get_real();
    let hotspot_intensity = (*args.add(12)).get_real();
    let jet_intensity = (*args.add(13)).get_real();
    let free_fall = (*args.add(14)).get_integer() != 0;
    let disk_thickness = (*args.add(15)).get_real();
    let render_mode = RenderMode::from_i64((*args.add(16)).get_integer());
    let projection = ProjectionMode::from_i64((*args.add(17)).get_integer());
    let stereo_mode = StereoMode::from_i64((*args.add(18)).get_integer());
    let stereo_baseline = (*args.add(19)).get_real();
    let bg_tensor = (*args.add(20)).get_mtensor();

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || !charge_dimless.is_finite()
        || spin_dimless * spin_dimless + charge_dimless * charge_dimless >= 0.9999
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let props = match compute_kerr_newman_properties(mass, spin_dimless, charge_dimless) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };

    if camera_distance <= props.outer_horizon * 1.05
        || disk_inner <= props.outer_horizon * 1.02
        || disk_outer <= disk_inner
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (bg_h, bg_w, _bg_c, bg_slice) = match read_real_tensor_3d(lib_data, bg_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let bg_tex = if bg_w > 1 && bg_h > 1 {
        Some(BackgroundTexture {
            width: bg_w,
            height: bg_h,
            data: bg_slice,
        })
    } else {
        None
    };

    let params = KerrRenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        spin_dimless,
        charge_dimless,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        show_disk,
        disk_phase,
        hotspot_intensity,
        jet_intensity,
        free_fall,
        disk_thickness,
        render_mode,
        projection,
        stereo_mode,
        stereo_baseline,
    };

    let buf = render_kerr_black_hole_image(&params, bg_tex);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders an Ellis / Morris-Thorne traversable wormhole connecting two skies.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Integer, {Real, 3}, {Real, 3}} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_wormhole(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 10 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let throat_radius = (*args.add(2)).get_real();
    let camera_l = (*args.add(3)).get_real();
    let yaw_deg = (*args.add(4)).get_real();
    let pitch_deg = (*args.add(5)).get_real();
    let fov_deg = (*args.add(6)).get_real();
    let equirectangular = (*args.add(7)).get_integer() != 0;
    let bg_a_tensor = (*args.add(8)).get_mtensor();
    let bg_b_tensor = (*args.add(9)).get_mtensor();

    if width <= 0
        || height <= 0
        || !throat_radius.is_finite()
        || throat_radius <= 0.0
        || !camera_l.is_finite()
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let (ha, wa, _, slice_a) = match read_real_tensor_3d(lib_data, bg_a_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };
    let (hb, wb, _, slice_b) = match read_real_tensor_3d(lib_data, bg_b_tensor) {
        Ok(v) => v,
        Err(err) => return err,
    };

    let bg_a = if wa > 1 && ha > 1 {
        Some(BackgroundTexture {
            width: wa,
            height: ha,
            data: slice_a,
        })
    } else {
        None
    };
    let bg_b = if wb > 1 && hb > 1 {
        Some(BackgroundTexture {
            width: wb,
            height: hb,
            data: slice_b,
        })
    } else {
        None
    };

    let params = WormholeRenderParams {
        width: width as usize,
        height: height as usize,
        throat_radius,
        camera_l,
        yaw_deg,
        pitch_deg,
        fov_deg,
        equirectangular,
    };

    let buf = render_wormhole_image(&params, bg_a, bg_b);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Renders EHT-style Stokes `(I, Q, U)` synchrotron map via Walker-Penrose parallel transport.
/// Signature: `{Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_render_kerr_polarization(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 10 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let width = (*args.add(0)).get_integer();
    let height = (*args.add(1)).get_integer();
    let mass = (*args.add(2)).get_real();
    let spin_dimless = (*args.add(3)).get_real();
    let camera_distance = (*args.add(4)).get_real();
    let inclination_deg = (*args.add(5)).get_real();
    let disk_inner = (*args.add(6)).get_real();
    let disk_outer = (*args.add(7)).get_real();
    let fov_deg = (*args.add(8)).get_real();
    let field_mode = MagneticFieldMode::from_i64((*args.add(9)).get_integer());

    if width <= 0
        || height <= 0
        || !mass.is_finite()
        || mass <= 0.0
        || !spin_dimless.is_finite()
        || spin_dimless.abs() >= 0.9999
        || disk_outer <= disk_inner
        || fov_deg <= 0.0
        || fov_deg >= 175.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let props = match compute_kerr_newman_properties(mass, spin_dimless, 0.0) {
        Ok(p) => p,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };
    if camera_distance <= props.outer_horizon * 1.1 || disk_inner <= props.outer_horizon * 1.01 {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let params = PolarizationRenderParams {
        width: width as usize,
        height: height as usize,
        mass,
        spin_dimless,
        camera_distance,
        inclination_deg,
        disk_inner,
        disk_outer,
        fov_deg,
        field_mode,
    };

    let buf = render_kerr_polarization_stokes(&params);
    let dims = [height, width, 3];

    match create_real_tensor(lib_data, &dims, &buf) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Computes a relativistically broadened emission line profile `{{g, flux}, ...}`.
/// Signature: `{Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, Integer} -> {Real, 2}`
#[no_mangle]
pub unsafe extern "C" fn eh_kerr_line_profile(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 11 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();
    let charge_dimless = (*args.add(2)).get_real();
    let inclination_deg = (*args.add(3)).get_real();
    let disk_inner = (*args.add(4)).get_real();
    let disk_outer = (*args.add(5)).get_real();
    let emissivity_index = (*args.add(6)).get_real();
    let n_bins = (*args.add(7)).get_integer();
    let g_min = (*args.add(8)).get_real();
    let g_max = (*args.add(9)).get_real();
    let resolution = (*args.add(10)).get_integer();

    if !mass.is_finite()
        || mass <= 0.0
        || spin_dimless * spin_dimless + charge_dimless * charge_dimless >= 0.9999
        || disk_outer <= disk_inner
        || n_bins < 16
        || g_max <= g_min
        || resolution < 32
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let pts = compute_kerr_line_profile(
        mass,
        spin_dimless,
        charge_dimless,
        inclination_deg,
        disk_inner,
        disk_outer,
        emissivity_index,
        n_bins as usize,
        g_min,
        g_max,
        resolution as usize,
    );
    let n_pts = (pts.len() / 2) as mint;
    let dims = [n_pts, 2];

    match create_real_tensor(lib_data, &dims, &pts) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Integrates a 3D cloud of stellar test particles undergoing Kerr tidal disruption.
/// Signature: `{Real, Real, Real, Real, Real, Real, Real, Real, Integer, Integer, Integer, Real} -> {Real, 3}`
#[no_mangle]
pub unsafe extern "C" fn eh_trace_tidal_disruption(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 12 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let mass = (*args.add(0)).get_real();
    let spin_dimless = (*args.add(1)).get_real();
    let r0 = (*args.add(2)).get_real();
    let theta0 = (*args.add(3)).get_real();
    let vr0 = (*args.add(4)).get_real();
    let vtheta0 = (*args.add(5)).get_real();
    let vphi0 = (*args.add(6)).get_real();
    let star_radius = (*args.add(7)).get_real();
    let n_particles = (*args.add(8)).get_integer();
    let n_snapshots = (*args.add(9)).get_integer();
    let steps_per_snapshot = (*args.add(10)).get_integer();
    let dt_proper = (*args.add(11)).get_real();

    if !mass.is_finite()
        || mass <= 0.0
        || spin_dimless.abs() >= 0.9999
        || r0 <= 2.2 * mass
        || star_radius <= 0.0
        || n_particles < 12
        || n_snapshots < 2
        || steps_per_snapshot < 1
        || dt_proper <= 0.0
    {
        return LIBRARY_NUMERICAL_ERROR;
    }

    let np = (n_particles as usize).clamp(12, 2000);
    let ns = (n_snapshots as usize).clamp(2, 500);
    let out = trace_kerr_tidal_disruption(
        mass,
        spin_dimless,
        r0,
        theta0,
        vr0,
        vtheta0,
        vphi0,
        star_radius,
        np,
        ns,
        steps_per_snapshot as usize,
        dt_proper,
    );
    let dims = [ns as mint, np as mint, 3];

    match create_real_tensor(lib_data, &dims, &out) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Computes an inspiral-merger-ringdown gravitational-wave strain time series.
/// Signature: `{Real, Real, Real, Real, Real, Real} -> {Real, 2}`
/// Args: `(m1Msun, m2Msun, distanceMpc, inclinationDeg, durationSec, sampleRate)`
/// Returns `N x 4` tensor of `{t, hPlus, hCross, freqHz}`.
#[no_mangle]
pub unsafe extern "C" fn eh_binary_waveform(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 6 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let m1 = (*args.add(0)).get_real();
    let m2 = (*args.add(1)).get_real();
    let dist_mpc = (*args.add(2)).get_real();
    let inc_deg = (*args.add(3)).get_real();
    let duration_sec = (*args.add(4)).get_real();
    let sample_rate = (*args.add(5)).get_real();

    let wf = match compute_binary_waveform(m1, m2, dist_mpc, inc_deg, duration_sec, sample_rate) {
        Ok(v) => v,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };
    let n_pts = (wf.samples.len() / 4) as mint;
    let dims = [n_pts, 4];

    match create_real_tensor(lib_data, &dims, &wf.samples) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}

/// Returns remnant & peak metadata for a binary black hole waveform.
/// Signature: `{Real, Real, Real, Real, Real, Real} -> {Real, 1}`
/// Returns `{chirpMass, finalMass, finalSpin, qnmFreqHz, qnmTauSec, peakStrain}`.
#[no_mangle]
pub unsafe extern "C" fn eh_binary_waveform_meta(
    lib_data: WolframLibraryData,
    argc: mint,
    args: *const MArgument,
    res: MArgument,
) -> errcode_t {
    if argc != 6 {
        return LIBRARY_FUNCTION_ERROR;
    }
    let m1 = (*args.add(0)).get_real();
    let m2 = (*args.add(1)).get_real();
    let dist_mpc = (*args.add(2)).get_real();
    let inc_deg = (*args.add(3)).get_real();
    let duration_sec = (*args.add(4)).get_real();
    let sample_rate = (*args.add(5)).get_real();

    let wf = match compute_binary_waveform(m1, m2, dist_mpc, inc_deg, duration_sec, sample_rate) {
        Ok(v) => v,
        Err(_) => return LIBRARY_NUMERICAL_ERROR,
    };
    let data = [
        wf.chirp_mass,
        wf.final_mass,
        wf.final_spin,
        wf.qnm_freq_hz,
        wf.qnm_tau_sec,
        wf.peak_strain,
    ];
    let dims = [data.len() as mint];

    match create_real_tensor(lib_data, &dims, &data) {
        Ok(tensor) => {
            res.set_mtensor(tensor);
            LIBRARY_NO_ERROR
        }
        Err(err) => err,
    }
}
