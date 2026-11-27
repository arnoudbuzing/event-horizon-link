# EventHorizonLink

A **Wolfram Language paclet + Rust (`LibraryLink`)** project for simulating and visualizing black holes, gravitational lensing, and relativistic accretion disks.

## Structure

- `Cargo.toml`, `src/` — Rust `cdylib` (`event_horizon_link`) implementing direct `WolframLibrary.h` (ABI v8) bindings, Kerr/Schwarzschild metric properties, exact RK4 Schwarzschild null geodesic integration, and a multithreaded relativistic accretion-disk raytracer.
- `EventHorizonLink/` — Wolfram Language paclet (`ArnoudBuzing/EventHorizonLink`) with `PacletInfo.wl`, `Kernel/EventHorizonLink.wl`, and `LibraryResources/$SystemID/libevent_horizon_link.dylib`.
- `scripts/` — Build, test, and preview scripts:
  - `scripts/build_rust.sh` — builds the release Rust `.dylib` and installs it into `EventHorizonLink/LibraryResources/MacOSX-ARM64/`.
  - `scripts/report.wl` — runs the `VerificationTest` suite in `tests/`.
  - `scripts/render_preview.wl` — renders sample images into `images/`.
- `tests/` — `VerificationTest` (`.wlt`) regression unit tests.

## Quick Start

```sh
# 1. Build the Rust LibraryLink library and copy it into the paclet
./scripts/build_rust.sh

# 2. Run Rust unit tests
cargo test

# 3. Run Wolfram Language VerificationTest suite
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/report.wl

# 4. Render preview images
/Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/render_preview.wl
```

## Wolfram Language Usage

```wl
PacletDirectoryLoad["EventHorizonLink"];
Needs["ArnoudBuzing`EventHorizonLink`"];

BlackHoleProperties[1.0, 0.9]
BlackHoleGeodesicPlot[1.0]
BlackHoleRender[ImageSize -> {720, 405}, "Inclination" -> 14.0]
```
