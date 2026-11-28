#!/usr/bin/env bash
set -euo pipefail

ROOT_DIR="$(cd "$(dirname "$0")/.." && pwd)"
FRAMES_ROOT="$ROOT_DIR/build/frames"
OUT_DIR="$ROOT_DIR/web/videos"
mkdir -p "$OUT_DIR"

VIDEOS=(
  kerr_spin_up
  inclination_flyby
  camera_plunge
  einstein_ring_transit
  kerr_skybox_lensing
  geodesic_sweep
  disk_expansion
  retrograde_vs_prograde
  fov_dolly_zoom
  checkerboard_lensing
  prograde_vs_retrograde_split
  eht_telescope_blur
  wavefront_caustic
  milky_way_starfield_orbit
  orbiting_hotspot_flare
  zoom_whirl_orbit
  tidal_disruption
  relativistic_jets
  freefall_plunge
  kerr_3d_precession
  kerr_shadow_morph
  binary_black_hole_orbit
  thick_torus_and_diagnostics
  wormhole_flythrough
  kerr_newman_charge_sweep
  black_hole_360_panorama
  black_hole_stereo_anaglyph
  eht_polarization_swirl
  xray_iron_line_profile
  kerr_3d_tidal_disruption
  gw150914_chirp_merger
  flamm_paraboloid_embedding
  kerr_horizon_smarr_embedding
)

for name in "${VIDEOS[@]}"; do
  echo "Encoding $name.mp4..."
  if [[ -f "$FRAMES_ROOT/$name/chirp.wav" ]]; then
    ffmpeg -y -loglevel error \
      -framerate 24 \
      -i "$FRAMES_ROOT/$name/frame_%04d.png" \
      -i "$FRAMES_ROOT/$name/chirp.wav" \
      -c:v libx264 -pix_fmt yuv420p -crf 20 -preset medium \
      -c:a aac -b:a 128k -shortest \
      -movflags +faststart \
      "$OUT_DIR/$name.mp4"
  else
    ffmpeg -y -loglevel error \
      -framerate 24 \
      -i "$FRAMES_ROOT/$name/frame_%04d.png" \
      -c:v libx264 -pix_fmt yuv420p -crf 20 -preset medium \
      -movflags +faststart \
      "$OUT_DIR/$name.mp4"
  fi
done

ls -lh "$OUT_DIR"/*.mp4
