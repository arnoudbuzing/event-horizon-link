(* ::Package:: *)

BeginPackage["ArnoudBuzing`EventHorizonLink`"];

EventHorizonLibraryVersion::usage =
  "EventHorizonLibraryVersion[] returns the version integer of the loaded EventHorizonLink simulation engine.";

BlackHoleProperties::usage =
  "BlackHoleProperties[mass] returns an Association of characteristic Schwarzschild radii in geometric units (G = c = 1).\n" <>
  "BlackHoleProperties[mass, spin] returns characteristic Kerr black hole radii for dimensionless spin a* in [-1, 1].\n" <>
  "BlackHoleProperties[mass, spin, charge] returns characteristic Kerr-Newman black hole radii for dimensionless spin and electric charge satisfying a*^2 + q*^2 <= 1.";

TraceNullGeodesic::usage =
  "TraceNullGeodesic[mass, impactParameter] integrates an equatorial Schwarzschild null geodesic starting at {-startX, impactParameter} and returns a list of {x, y} points.";

BlackHoleGeodesicPlot::usage =
  "BlackHoleGeodesicPlot[mass] plots a bundle of lensed null geodesics bending around a Schwarzschild black hole.\n" <>
  "BlackHoleGeodesicPlot[mass, impactParameters] plots null geodesics for the specified list of impact parameters.";

TraceMassiveOrbit::usage =
  "TraceMassiveOrbit[mass, r0, vr0, vphi0] integrates an equatorial Schwarzschild timelike (massive-particle) orbit starting at {r0, 0} with proper-time velocity {vr0, vphi0}, returning a list of {x, y} points.";

BlackHoleOrbitPlot::usage =
  "BlackHoleOrbitPlot[mass, r0, vr0, vphi0] plots a relativistic massive-particle orbit (perihelion precession, zoom-whirl, or plunge) around a Schwarzschild black hole.";

BlackHoleShadowCurve::usage =
  "BlackHoleShadowCurve[mass, spin, inclination] returns Bardeen's exact analytical Kerr or Kerr-Newman black hole shadow boundary {alpha, beta} in the observer's sky plane.";

TraceKerrOrbit::usage =
  "TraceKerrOrbit[mass, spin, r0, theta0, vr0, vtheta0, vphi0] integrates an exact 3D Kerr timelike geodesic in Boyer-Lindquist coordinates, returning a list of {x, y, z} points.";

BlackHoleOrbitPlot3D::usage =
  "BlackHoleOrbitPlot3D[mass, spin, r0, theta0, vr0, vtheta0, vphi0] renders a 3D plot of a precessing Kerr massive-particle orbit together with the event horizon and translucent oblate ergosphere.";

BinaryBlackHoleRender::usage =
  "BinaryBlackHoleRender[] renders a relativistic raytraced Image of an orbiting Majumdar-Papapetrou binary black hole system with secondary eyebrow shadows and an optional circumbinary accretion disk.";

WormholeRender::usage =
  "WormholeRender[] renders a relativistic raytraced Image of a traversable Morris-Thorne wormhole connecting two distinct universes.";

BlackHolePolarizationPlot::usage =
  "BlackHolePolarizationPlot[] renders an Event Horizon Telescope style polarized synchrotron swirl map using exact Walker-Penrose parallel transport in Kerr spacetime.";

BlackHoleSpectrum::usage =
  "BlackHoleSpectrum[spin, inclination] computes a relativistically broadened accretion disk emission line profile {energyKeV, normalizedFlux}.";

BlackHoleSpectrumPlot::usage =
  "BlackHoleSpectrumPlot[spin, inclination] plots a relativistically broadened 6.4 keV Fe K-alpha X-ray emission line profile.";

TraceTidalDisruption::usage =
  "TraceTidalDisruption[mass, spin, r0, theta0, vr0, vtheta0, vphi0] integrates a 3D cloud of stellar test particles undergoing relativistic tidal disruption in Kerr spacetime.";

BlackHoleTidalPlot3D::usage =
  "BlackHoleTidalPlot3D[mass, spin, r0, theta0, vr0, vtheta0, vphi0] renders a 3D visualization of a star being tidally stretched around a rotating Kerr black hole and its ergosphere.";

BinaryBlackHoleWaveform::usage =
  "BinaryBlackHoleWaveform[m1, m2] computes an inspiral-merger-ringdown gravitational-wave strain time series and remnant properties for component masses m1 and m2 (in solar masses).";

BinaryBlackHoleAudio::usage =
  "BinaryBlackHoleAudio[m1, m2] synthesizes a normalized Audio chirp waveform from a binary black hole merger.";

BinaryBlackHoleWaveformPlot::usage =
  "BinaryBlackHoleWaveformPlot[m1, m2] plots gravitational-wave polarizations h+(t), hx(t) and instantaneous chirp frequency f(t) for a binary merger.";

BlackHolePreset::usage =
  "BlackHolePreset[] lists known astrophysical and fictional black hole presets.\n" <>
  "BlackHolePreset[name] returns physical scales, Quantity-tagged observables, and ready-to-use render options for a named preset.";

BlackHoleEmbeddingPlot3D::usage =
  "BlackHoleEmbeddingPlot3D[] renders a 3D curved-space Flamm paraboloid or Smarr Kerr horizon isometric embedding diagram.";

BlackHoleRender::usage =
  "BlackHoleRender[] renders a relativistic raytraced Image of a Schwarzschild, rotating Kerr, or charged Kerr-Newman black hole with a glowing Doppler-beamed accretion disk, optional polar jets, free-fall observer frame, 360-degree panoramas, and stereoscopic 3D output.";

Begin["`Private`"];

$pacletRoot = DirectoryName[$InputFileName, 2];

resolveLibraryPath[] := Module[{found, libName, candidate},
  found = Quiet[FindLibrary["event_horizon_link"]];
  If[StringQ[found] && FileExistsQ[found],
    Return[found]
  ];
  found = Quiet[FindLibrary["libevent_horizon_link"]];
  If[StringQ[found] && FileExistsQ[found],
    Return[found]
  ];
  libName = Switch[$OperatingSystem,
    "MacOSX", "libevent_horizon_link.dylib",
    "Windows", "event_horizon_link.dll",
    _, "libevent_horizon_link.so"
  ];
  candidate = FileNameJoin[{$pacletRoot, "LibraryResources", $SystemID, libName}];
  If[FileExistsQ[candidate], candidate, $Failed]
];

$libraryPath := $libraryPath = resolveLibraryPath[];

$libVersionFn := $libVersionFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[$libraryPath, "eh_library_version", {}, Integer],
    $Failed
  ];

$libPropertiesFn := $libPropertiesFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[$libraryPath, "eh_black_hole_properties", {Real, Real}, {Real, 1}],
    $Failed
  ];

$libTraceGeodesicFn := $libTraceGeodesicFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[$libraryPath, "eh_trace_geodesic", {Real, Real, Real, Integer, Real}, {Real, 2}],
    $Failed
  ];

$libRenderBlackHoleFn := $libRenderBlackHoleFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_black_hole",
      {Integer, Integer, Real, Real, Real, Real, Real, Real},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderKerrBlackHoleFn := $libRenderKerrBlackHoleFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_kerr_black_hole",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderBlackHoleBgFn := $libRenderBlackHoleBgFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_black_hole_bg",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Integer, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderKerrBlackHoleBgFn := $libRenderKerrBlackHoleBgFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_kerr_black_hole_bg",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libTraceMassiveOrbitFn := $libTraceMassiveOrbitFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_trace_massive_orbit",
      {Real, Real, Real, Real, Integer, Real},
      {Real, 2}
    ],
    $Failed
  ];

$libRenderBlackHoleExFn := $libRenderBlackHoleExFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_black_hole_ex",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Integer, Real, Real, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderKerrBlackHoleExFn := $libRenderKerrBlackHoleExFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_kerr_black_hole_ex",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderKerrFullFn := $libRenderKerrFullFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_kerr_full",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, Real, Integer, Real, Integer, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libKerrShadowCurveFn := $libKerrShadowCurveFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_kerr_shadow_curve",
      {Real, Real, Real, Integer},
      {Real, 2}
    ],
    $Failed
  ];

$libTraceKerrOrbit3DFn := $libTraceKerrOrbit3DFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_trace_kerr_orbit_3d",
      {Real, Real, Real, Real, Real, Real, Real, Integer, Real},
      {Real, 2}
    ],
    $Failed
  ];

$libRenderBinaryFn := $libRenderBinaryFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_binary_black_hole",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libKerrNewmanPropsFn := $libKerrNewmanPropsFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_kerr_newman_properties",
      {Real, Real, Real},
      {Real, 1}
    ],
    $Failed
  ];

$libKerrNewmanShadowCurveFn := $libKerrNewmanShadowCurveFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_kerr_newman_shadow_curve",
      {Real, Real, Real, Real, Integer},
      {Real, 2}
    ],
    $Failed
  ];

$libRenderKerrV2Fn := $libRenderKerrV2Fn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_kerr_v2",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, Real, Integer, Real, Integer, Integer, Integer, Real, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderWormholeFn := $libRenderWormholeFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_wormhole",
      {Integer, Integer, Real, Real, Real, Real, Real, Integer, {Real, 3}, {Real, 3}},
      {Real, 3}
    ],
    $Failed
  ];

$libRenderPolarizationFn := $libRenderPolarizationFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_render_kerr_polarization",
      {Integer, Integer, Real, Real, Real, Real, Real, Real, Real, Integer},
      {Real, 3}
    ],
    $Failed
  ];

$libLineProfileFn := $libLineProfileFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_kerr_line_profile",
      {Real, Real, Real, Real, Real, Real, Real, Integer, Real, Real, Integer},
      {Real, 2}
    ],
    $Failed
  ];

$libTraceTidalFn := $libTraceTidalFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_trace_tidal_disruption",
      {Real, Real, Real, Real, Real, Real, Real, Real, Integer, Integer, Integer, Real},
      {Real, 3}
    ],
    $Failed
  ];

$libBinaryWaveformFn := $libBinaryWaveformFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_binary_waveform",
      {Real, Real, Real, Real, Real, Real},
      {Real, 2}
    ],
    $Failed
  ];

$libBinaryWaveformMetaFn := $libBinaryWaveformMetaFn =
  If[StringQ[$libraryPath],
    LibraryFunctionLoad[
      $libraryPath,
      "eh_binary_waveform_meta",
      {Real, Real, Real, Real, Real, Real},
      {Real, 1}
    ],
    $Failed
  ];

EventHorizonLibraryVersion::nolib = "The native EventHorizonLink simulation library could not be found for `1`.";

EventHorizonLibraryVersion[] := Module[{fn = $libVersionFn},
  If[fn === $Failed,
    Message[EventHorizonLibraryVersion::nolib, $SystemID];
    Return[$Failed]
  ];
  fn[]
];

BlackHoleProperties::badargs = "Mass must be positive and dimensionless spin and charge must satisfy a*^2 + q*^2 <= 1.";

BlackHoleProperties[mass_?NumericQ] := BlackHoleProperties[mass, 0.0, 0.0];

BlackHoleProperties[mass_?NumericQ, spin_?NumericQ] := BlackHoleProperties[mass, spin, 0.0];

BlackHoleProperties[mass_?NumericQ, spin_?NumericQ, charge_?NumericQ] := Module[
  {fn, m, a, q, vals},
  m = N[mass];
  a = N[spin];
  q = N[charge];
  If[!NumericQ[m] || m <= 0 || !NumericQ[a] || !NumericQ[q] || a^2 + q^2 > 1.0 + 10^-12,
    Message[BlackHoleProperties::badargs];
    Return[$Failed]
  ];
  fn = If[q == 0.0, $libPropertiesFn, $libKerrNewmanPropsFn];
  If[fn === $Failed,
    Message[EventHorizonLibraryVersion::nolib, $SystemID];
    Return[$Failed]
  ];
  vals = If[q == 0.0, fn[m, a], fn[m, a, q]];
  If[!ListQ[vals] || Length[vals] != 10, Return[$Failed]];
  <|
    "Mass" -> vals[[1]],
    "Spin" -> vals[[2]],
    "Charge" -> q * vals[[1]],
    "OuterHorizon" -> vals[[3]],
    "InnerHorizon" -> vals[[4]],
    "EquatorialErgosphere" -> vals[[5]],
    "ProgradePhotonOrbit" -> vals[[6]],
    "RetrogradePhotonOrbit" -> vals[[7]],
    "ProgradeISCO" -> vals[[8]],
    "RetrogradeISCO" -> vals[[9]],
    "CriticalImpactParameter" -> vals[[10]]
  |>
];

Options[TraceNullGeodesic] = {
  "StartX" -> 30.0,
  "MaxSteps" -> 2500,
  "StepSize" -> 0.2
};

TraceNullGeodesic[mass_?NumericQ, impactParameter_?NumericQ, opts : OptionsPattern[]] :=
  Module[{fn = $libTraceGeodesicFn, startX, maxSteps, stepSize},
    If[fn === $Failed,
      Message[EventHorizonLibraryVersion::nolib, $SystemID];
      Return[$Failed]
    ];
    startX = N[OptionValue["StartX"]];
    maxSteps = Round[OptionValue["MaxSteps"]];
    stepSize = N[OptionValue["StepSize"]];
    fn[N[mass], N[impactParameter], startX, maxSteps, stepSize]
  ];

Options[BlackHoleGeodesicPlot] = Join[
  Options[TraceNullGeodesic],
  {
    ImageSize -> 560,
    PlotRange -> Automatic,
    Background -> RGBColor[0.03, 0.04, 0.08]
  }
];

BlackHoleGeodesicPlot[opts : OptionsPattern[]] :=
  BlackHoleGeodesicPlot[1.0, opts];

BlackHoleGeodesicPlot[mass_?NumericQ, opts : OptionsPattern[]] :=
  BlackHoleGeodesicPlot[
    mass,
    Join[
      Range[-12.0 * mass, -5.4 * mass, 1.1 * mass],
      {-5.25 * mass, -5.1 * mass, -4.0 * mass, -2.5 * mass, 2.5 * mass, 4.0 * mass, 5.1 * mass, 5.25 * mass},
      Range[5.4 * mass, 12.0 * mass, 1.1 * mass]
    ],
    opts
  ];

BlackHoleGeodesicPlot[mass_?NumericQ, impactParameters_List, opts : OptionsPattern[]] :=
  Module[{m = N[mass], rHorizon, rPhoton, rISCO, bCrit, rays, primitives, range},
    rHorizon = 2.0 * m;
    rPhoton = 3.0 * m;
    rISCO = 6.0 * m;
    bCrit = 3.0 * Sqrt[3.0] * m;
    rays = Table[
      With[{pts = TraceNullGeodesic[m, b, FilterRules[{opts}, Options[TraceNullGeodesic]]]},
        {
          If[Abs[b] < bCrit,
            Directive[RGBColor[1.0, 0.42, 0.22], Opacity[0.85], AbsoluteThickness[1.2]],
            Directive[RGBColor[0.45, 0.82, 1.0], Opacity[0.85], AbsoluteThickness[1.2]]
          ],
          Line[pts]
        }
      ],
      {b, impactParameters}
    ];
    range = Replace[OptionValue[PlotRange], Automatic -> {{-22.0 * m, 22.0 * m}, {-16.0 * m, 16.0 * m}}];
    primitives = Join[
      rays,
      {
        {Directive[RGBColor[0.95, 0.78, 0.35], Dashed, Opacity[0.75], AbsoluteThickness[1.2]], Circle[{0, 0}, rPhoton]},
        {Directive[RGBColor[0.65, 0.72, 0.85], Dotted, Opacity[0.55], AbsoluteThickness[1.0]], Circle[{0, 0}, rISCO]},
        {Directive[Black, EdgeForm[Directive[RGBColor[1.0, 0.65, 0.3], AbsoluteThickness[1.4]]]], Disk[{0, 0}, rHorizon]}
      }
    ];
    Graphics[
      primitives,
      PlotRange -> range,
      Background -> OptionValue[Background],
      ImageSize -> OptionValue[ImageSize],
      Frame -> True,
      FrameStyle -> Directive[GrayLevel[0.65], 11],
      FrameLabel -> {"x / M", "y / M"},
      PlotLabel -> Style["Schwarzschild Null Geodesics", White, 13, Bold]
    ]
  ];

Options[TraceMassiveOrbit] = {
  "MaxSteps" -> 4000,
  "StepSize" -> 0.2
};

TraceMassiveOrbit[mass_?NumericQ, r0_?NumericQ, vr0_?NumericQ, vphi0_?NumericQ, opts : OptionsPattern[]] :=
  Module[{fn = $libTraceMassiveOrbitFn, maxSteps, stepSize},
    If[fn === $Failed,
      Message[EventHorizonLibraryVersion::nolib, $SystemID];
      Return[$Failed]
    ];
    maxSteps = Round[OptionValue["MaxSteps"]];
    stepSize = N[OptionValue["StepSize"]];
    fn[N[mass], N[r0], N[vr0], N[vphi0], maxSteps, stepSize]
  ];

Options[BlackHoleOrbitPlot] = Join[
  Options[TraceMassiveOrbit],
  {
    ImageSize -> 560,
    PlotRange -> Automatic,
    Background -> RGBColor[0.03, 0.04, 0.08]
  }
];

BlackHoleOrbitPlot[mass_?NumericQ, r0_?NumericQ, vr0_?NumericQ, vphi0_?NumericQ, opts : OptionsPattern[]] :=
  Module[{m = N[mass], pts, rHorizon, rPhoton, rISCO, maxExtent, range},
    pts = TraceMassiveOrbit[m, r0, vr0, vphi0, FilterRules[{opts}, Options[TraceMassiveOrbit]]];
    If[!MatrixQ[pts, NumericQ], Return[$Failed]];
    rHorizon = 2.0 * m;
    rPhoton = 3.0 * m;
    rISCO = 6.0 * m;
    maxExtent = Max[12.0 * m, 1.15 * Max[Abs[pts]]];
    range = Replace[OptionValue[PlotRange], Automatic -> {{-maxExtent, maxExtent}, {-maxExtent, maxExtent}}];
    Graphics[
      {
        {Directive[RGBColor[0.95, 0.78, 0.35], Dashed, Opacity[0.65], AbsoluteThickness[1.1]], Circle[{0, 0}, rPhoton]},
        {Directive[RGBColor[0.65, 0.72, 0.85], Dotted, Opacity[0.55], AbsoluteThickness[1.0]], Circle[{0, 0}, rISCO]},
        {Directive[RGBColor[0.40, 0.88, 1.0], Opacity[0.9], AbsoluteThickness[1.5]], Line[pts]},
        {Directive[RGBColor[1.0, 0.85, 0.35], PointSize[0.016]], Point[First[pts]]},
        {Directive[Black, EdgeForm[Directive[RGBColor[1.0, 0.65, 0.3], AbsoluteThickness[1.4]]]], Disk[{0, 0}, rHorizon]}
      },
      PlotRange -> range,
      Background -> OptionValue[Background],
      ImageSize -> OptionValue[ImageSize],
      Frame -> True,
      FrameStyle -> Directive[GrayLevel[0.65], 11],
      FrameLabel -> {"x / M", "y / M"},
      PlotLabel -> Style["Schwarzschild Relativistic Orbit", White, 13, Bold]
    ]
  ];

Options[BlackHoleShadowCurve] = {
  "Samples" -> 200,
  "Charge" -> 0.0
};

BlackHoleShadowCurve[mass_?NumericQ, spin_?NumericQ, inclination_?NumericQ, opts : OptionsPattern[]] :=
  Module[{fn = $libKerrNewmanShadowCurveFn, n, q},
    If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
    n = Round[OptionValue["Samples"]];
    q = N[OptionValue["Charge"]];
    fn[N[mass], N[spin], q, N[inclination], n]
  ];

BlackHoleShadowCurve[mass_?NumericQ, spin_?NumericQ, opts : OptionsPattern[]] :=
  BlackHoleShadowCurve[mass, spin, 0.0, opts];

Options[TraceKerrOrbit] = {
  "MaxSteps" -> 4000,
  "StepSize" -> 0.25
};

TraceKerrOrbit[mass_?NumericQ, spin_?NumericQ, r0_?NumericQ, theta0_?NumericQ, vr0_?NumericQ, vtheta0_?NumericQ, vphi0_?NumericQ, opts : OptionsPattern[]] :=
  Module[{fn = $libTraceKerrOrbit3DFn, maxSteps, stepSize},
    If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
    maxSteps = Round[OptionValue["MaxSteps"]];
    stepSize = N[OptionValue["StepSize"]];
    fn[N[mass], N[spin], N[r0], N[theta0], N[vr0], N[vtheta0], N[vphi0], maxSteps, stepSize]
  ];

Options[BlackHoleOrbitPlot3D] = Join[
  Options[TraceKerrOrbit],
  {
    ImageSize -> 560,
    ViewPoint -> {2.1, -1.8, 1.1},
    Background -> RGBColor[0.03, 0.04, 0.08]
  }
];

BlackHoleOrbitPlot3D[mass_?NumericQ, spin_?NumericQ, r0_?NumericQ, theta0_?NumericQ, vr0_?NumericQ, vtheta0_?NumericQ, vphi0_?NumericQ, opts : OptionsPattern[]] :=
  Module[{m = N[mass], aStar = N[spin], a, props, rPlus, pts, ergoMesh},
    pts = TraceKerrOrbit[m, aStar, r0, theta0, vr0, vtheta0, vphi0, FilterRules[{opts}, Options[TraceKerrOrbit]]];
    If[!MatrixQ[pts, NumericQ], Return[$Failed]];
    a = aStar * m;
    props = BlackHoleProperties[m, aStar];
    rPlus = props["OuterHorizon"];
    ergoMesh = ParametricPlot3D[
      With[{re = m + Sqrt[Max[0.0, m^2 - a^2 * Cos[th]^2]]},
        {Sqrt[re^2 + a^2] * Sin[th] * Cos[ph], Sqrt[re^2 + a^2] * Sin[th] * Sin[ph], re * Cos[th]}
      ],
      {th, 0.02, Pi - 0.02}, {ph, 0, 2 * Pi},
      Mesh -> None,
      PlotPoints -> 24,
      PlotStyle -> Directive[RGBColor[0.45, 0.72, 1.0], Opacity[0.24], Specularity[White, 20]]
    ];
    Show[
      ergoMesh,
      Graphics3D[{
        {Directive[Black, Specularity[RGBColor[1.0, 0.65, 0.3], 10]], Sphere[{0, 0, 0}, rPlus]},
        {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.45], AbsoluteThickness[1.2]], Line[{{0, 0, -4.5 * m}, {0, 0, 4.5 * m}}]},
        {Directive[RGBColor[0.35, 0.90, 1.0], AbsoluteThickness[1.8]], Line[pts]},
        {Directive[RGBColor[1.0, 0.90, 0.40], Sphere[First[pts], 0.35 * m]]}
      }],
      PlotRange -> All,
      Boxed -> False,
      Axes -> False,
      Background -> OptionValue[Background],
      ViewPoint -> OptionValue[ViewPoint],
      ImageSize -> OptionValue[ImageSize],
      Lighting -> "Neutral"
    ]
  ];

Options[BinaryBlackHoleRender] = {
  ImageSize -> {640, 360},
  "Mass1" -> 1.0,
  "Mass2" -> 1.0,
  "Separation" -> 4.5,
  "OrbitalPhase" -> 0.0,
  "CameraDistance" -> 18.0,
  "Inclination" -> 12.0,
  "FieldOfView" -> 45.0,
  "AccretionDisk" -> True,
  "BackgroundImage" -> None
};

BinaryBlackHoleRender[opts : OptionsPattern[]] := Module[
  {fn = $libRenderBinaryFn, size, width, height, m1, m2, sep, phase, camDist, inc, fov, showDisk, bgTensor, raw},
  If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
  size = OptionValue[ImageSize];
  {width, height} = If[ListQ[size] && Length[size] == 2, Round[size], {Round[size], Round[size * 9 / 16]}];
  m1 = N[OptionValue["Mass1"]];
  m2 = N[OptionValue["Mass2"]];
  sep = N[OptionValue["Separation"]];
  phase = N[OptionValue["OrbitalPhase"]];
  camDist = N[OptionValue["CameraDistance"]];
  inc = N[OptionValue["Inclination"]];
  fov = N[OptionValue["FieldOfView"]];
  showDisk = If[TrueQ[OptionValue["AccretionDisk"]], 1, 0];
  bgTensor = toBackgroundTensor[OptionValue["BackgroundImage"]];
  If[bgTensor === $Failed, Message[BlackHoleRender::badbg]; Return[$Failed]];
  raw = fn[width, height, m1, m2, sep, phase, camDist, inc, fov, showDisk, bgTensor];
  If[!ArrayQ[raw, 3], Return[$Failed]];
  Image[raw, "Real", ColorSpace -> "RGB"]
];

Options[WormholeRender] = {
  ImageSize -> {640, 360},
  "ThroatRadius" -> 1.5,
  "CameraPosition" -> 8.0,
  "Yaw" -> 0.0,
  "Pitch" -> 0.0,
  "FieldOfView" -> 55.0,
  "Projection" -> "Perspective",
  "BackgroundImageA" -> None,
  "BackgroundImageB" -> None
};

WormholeRender[opts : OptionsPattern[]] := Module[
  {fn = $libRenderWormholeFn, size, width, height, b0, camL, yaw, pitch, fov, eqInt, bgA, bgB, raw},
  If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
  size = OptionValue[ImageSize];
  {width, height} = If[ListQ[size] && Length[size] == 2, Round[size], {Round[size], Round[size * 9 / 16]}];
  b0 = N[OptionValue["ThroatRadius"]];
  camL = N[OptionValue["CameraPosition"]];
  yaw = N[OptionValue["Yaw"]];
  pitch = N[OptionValue["Pitch"]];
  fov = N[OptionValue["FieldOfView"]];
  eqInt = If[OptionValue["Projection"] === "Equirectangular", 1, 0];
  bgA = toBackgroundTensor[OptionValue["BackgroundImageA"]];
  bgB = toBackgroundTensor[OptionValue["BackgroundImageB"]];
  If[bgA === $Failed || bgB === $Failed, Message[BlackHoleRender::badbg]; Return[$Failed]];
  raw = fn[width, height, b0, camL, yaw, pitch, fov, eqInt, bgA, bgB];
  If[!ArrayQ[raw, 3], Return[$Failed]];
  Image[raw, "Real", ColorSpace -> "RGB"]
];

Options[BlackHoleRender] = {
  ImageSize -> {640, 360},
  "Mass" -> 1.0,
  "Spin" -> 0.0,
  "Charge" -> 0.0,
  "Metric" -> Automatic,
  "CameraDistance" -> 18.0,
  "Inclination" -> 14.0,
  "DiskInnerRadius" -> Automatic,
  "DiskOuterRadius" -> 16.0,
  "FieldOfView" -> 45.0,
  "AccretionDisk" -> True,
  "DiskPhase" -> 0.0,
  "HotSpot" -> 0.0,
  "Jets" -> 0.0,
  "ObserverFrame" -> "Static",
  "DiskThickness" -> 0.0,
  "RenderMode" -> "Realistic",
  "Projection" -> "Perspective",
  "Stereo" -> False,
  "StereoBaseline" -> 0.45,
  "SkyMap" -> Automatic,
  "BackgroundImage" -> None
};

BlackHoleRender::badspin = "Dimensionless spin `1` and charge `2` must satisfy spin^2 + charge^2 < 0.9999 for Kerr-Newman raytracing.";
BlackHoleRender::badbg = "BackgroundImage must be None or an Image.";

toBackgroundTensor[None] := {{{0.0, 0.0, 0.0}}};
toBackgroundTensor[img_?ImageQ] := Module[{rgb},
  rgb = ColorConvert[RemoveAlphaChannel[img], "RGB"];
  Developer`ToPackedArray[N[ImageData[rgb, "Real"]], Real]
];
toBackgroundTensor[_] := $Failed;

BlackHoleRender[opts : OptionsPattern[]] := Module[
  {size, width, height, mass, spin, charge, metric, useKerr, camDist, inc, diskInOpt, diskIn, diskOut, fov, showDisk, diskPhase, hotSpot, jetsOpt, jets, freeFall, diskThick, modeOpt, modeInt, projInt, stereoOpt, stereoInt, baseline, needsV2, skyOpt, bgOpt, bgTensor, props, fn, raw},
  size = OptionValue[ImageSize];
  {width, height} = If[ListQ[size] && Length[size] == 2, Round[size], {Round[size], Round[size * 9 / 16]}];
  mass = N[OptionValue["Mass"]];
  spin = N[OptionValue["Spin"]];
  charge = N[OptionValue["Charge"]];
  jetsOpt = OptionValue["Jets"];
  jets = Which[TrueQ[jetsOpt], 1.0, jetsOpt === False || jetsOpt === None, 0.0, NumericQ[jetsOpt], N[jetsOpt], True, 0.0];
  freeFall = If[OptionValue["ObserverFrame"] === "FreeFall", 1, 0];
  diskThick = N[OptionValue["DiskThickness"]];
  modeOpt = OptionValue["RenderMode"];
  modeInt = Switch[modeOpt, "Redshift", 1, "WindingNumber", 2, "TimeDelay", 3, _, 0];
  projInt = If[OptionValue["Projection"] === "Equirectangular", 1, 0];
  stereoOpt = OptionValue["Stereo"];
  stereoInt = Switch[stereoOpt, "Anaglyph", 1, True, 1, "SideBySide", 2, _, 0];
  baseline = N[OptionValue["StereoBaseline"]];
  needsV2 = jets > 0.0 || freeFall == 1 || diskThick > 0.0 || modeInt != 0 || charge != 0.0 || projInt != 0 || stereoInt != 0;

  metric = OptionValue["Metric"];
  useKerr = Switch[metric,
    "Kerr", True,
    "KerrNewman", True,
    "Schwarzschild", False,
    _, spin != 0.0 || needsV2
  ];
  If[useKerr && (!NumericQ[spin] || !NumericQ[charge] || spin^2 + charge^2 >= 0.9999),
    Message[BlackHoleRender::badspin, spin, charge];
    Return[$Failed]
  ];
  camDist = N[OptionValue["CameraDistance"]];
  inc = N[OptionValue["Inclination"]];
  diskInOpt = OptionValue["DiskInnerRadius"];
  diskIn = If[diskInOpt === Automatic,
    props = BlackHoleProperties[mass, If[useKerr, spin, 0.0], If[useKerr, charge, 0.0]];
    If[!AssociationQ[props], Return[$Failed]];
    If[spin >= 0.0, props["ProgradeISCO"], props["RetrogradeISCO"]],
    N[diskInOpt]
  ];
  diskOut = N[OptionValue["DiskOuterRadius"]];
  fov = N[OptionValue["FieldOfView"]];
  showDisk = If[TrueQ[OptionValue["AccretionDisk"]], 1, 0];
  diskPhase = N[OptionValue["DiskPhase"]];
  hotSpot = N[OptionValue["HotSpot"]];
  skyOpt = OptionValue["SkyMap"];
  bgOpt = If[skyOpt === Automatic, OptionValue["BackgroundImage"], skyOpt];
  bgTensor = toBackgroundTensor[bgOpt];
  If[bgTensor === $Failed,
    Message[BlackHoleRender::badbg];
    Return[$Failed]
  ];

  If[useKerr,
    fn = $libRenderKerrV2Fn;
    If[fn === $Failed,
      Message[EventHorizonLibraryVersion::nolib, $SystemID];
      Return[$Failed]
    ];
    raw = fn[width, height, mass, spin, charge, camDist, inc, diskIn, diskOut, fov, showDisk, diskPhase, hotSpot, jets, freeFall, diskThick, modeInt, projInt, stereoInt, baseline, bgTensor],
    fn = $libRenderBlackHoleExFn;
    If[fn === $Failed,
      Message[EventHorizonLibraryVersion::nolib, $SystemID];
      Return[$Failed]
    ];
    raw = fn[width, height, mass, camDist, inc, diskIn, diskOut, fov, showDisk, diskPhase, hotSpot, bgTensor]
  ];
  If[!ArrayQ[raw, 3], Return[$Failed]];
  Image[raw, "Real", ColorSpace -> "RGB"]
];

Options[BlackHolePolarizationPlot] = {
  ImageSize -> {560, 560},
  "Mass" -> 1.0,
  "Spin" -> 0.90,
  "CameraDistance" -> 26.0,
  "Inclination" -> 70.0,
  "DiskInnerRadius" -> Automatic,
  "DiskOuterRadius" -> 14.0,
  "FieldOfView" -> 58.0,
  "MagneticField" -> "Helical",
  "Resolution" -> {220, 220},
  "TickGrid" -> 22,
  "BlurRadius" -> 1.5,
  "ReturnStokes" -> False
};

BlackHolePolarizationPlot[opts : OptionsPattern[]] := Module[
  {fn = $libRenderPolarizationFn, res, w, h, m, aStar, camDist, inc, diskInOpt, diskIn, diskOut, fov, fieldInt, props, raw, iGrid, qGrid, uGrid, blurR, smooth, maxI, iNorm, bgImg, gridN, pMax, ticks, step, lenScale, pVal, chi, dx, dy, cx, cy, tickLen},
  If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
  res = OptionValue["Resolution"];
  {w, h} = If[ListQ[res] && Length[res] == 2, Round[res], {Round[res], Round[res]}];
  m = N[OptionValue["Mass"]];
  aStar = N[OptionValue["Spin"]];
  camDist = N[OptionValue["CameraDistance"]];
  inc = N[OptionValue["Inclination"]];
  diskInOpt = OptionValue["DiskInnerRadius"];
  diskIn = If[diskInOpt === Automatic,
    props = BlackHoleProperties[m, aStar];
    If[!AssociationQ[props], Return[$Failed]];
    If[aStar >= 0.0, props["ProgradeISCO"], props["RetrogradeISCO"]],
    N[diskInOpt]
  ];
  diskOut = N[OptionValue["DiskOuterRadius"]];
  fov = N[OptionValue["FieldOfView"]];
  fieldInt = Switch[OptionValue["MagneticField"], "Toroidal", 0, "Radial", 1, "Vertical", 2, "Poloidal", 2, _, 3];

  raw = fn[w, h, m, aStar, camDist, inc, diskIn, diskOut, fov, fieldInt];
  If[!ArrayQ[raw, 3], Return[$Failed]];
  iGrid = raw[[All, All, 1]];
  qGrid = raw[[All, All, 2]];
  uGrid = raw[[All, All, 3]];

  blurR = N[OptionValue["BlurRadius"]];
  smooth[mat_] := If[blurR > 0.0, GaussianFilter[mat, {Ceiling[3 * blurR], blurR}], mat];
  iGrid = smooth[iGrid];
  qGrid = smooth[qGrid];
  uGrid = smooth[uGrid];

  If[TrueQ[OptionValue["ReturnStokes"]],
    Return[<|"I" -> iGrid, "Q" -> qGrid, "U" -> uGrid|>]
  ];

  maxI = Max[iGrid, 10^-9];
  iNorm = Clip[(iGrid / maxI)^0.72, {0.0, 1.0}];
  bgImg = Colorize[Image[iNorm, "Real"], ColorFunction -> "SolarColors"];

  gridN = Max[8, Round[OptionValue["TickGrid"]]];
  step = Max[1, Floor[Min[w, h] / gridN]];
  lenScale = 0.85 * step;
  pMax = Max[Sqrt[qGrid^2 + uGrid^2], 10^-9];

  ticks = Reap[
    Do[
      pVal = Sqrt[qGrid[[r, c]]^2 + uGrid[[r, c]]^2];
      If[pVal > 0.05 * pMax && iGrid[[r, c]] > 0.05 * maxI,
        chi = 0.5 * ArcTan[qGrid[[r, c]], uGrid[[r, c]]];
        tickLen = lenScale * (pVal / pMax)^0.6;
        dx = 0.5 * tickLen * Cos[chi];
        dy = 0.5 * tickLen * Sin[chi];
        cx = c - 0.5;
        cy = h - r + 0.5;
        Sow[Line[{{cx - dx, cy - dy}, {cx + dx, cy + dy}}]]
      ],
      {r, Ceiling[step / 2], h, step},
      {c, Ceiling[step / 2], w, step}
    ]
  ][[2]];
  ticks = If[Length[ticks] > 0, First[ticks], {}];

  Show[
    bgImg,
    Graphics[{Directive[White, Opacity[0.88], AbsoluteThickness[1.4], CapForm["Round"]], ticks}],
    ImageSize -> OptionValue[ImageSize],
    PlotRange -> {{0, w}, {0, h}},
    PlotRangePadding -> 0
  ]
];

Options[BlackHoleSpectrum] = {
  "Mass" -> 1.0,
  "Charge" -> 0.0,
  "DiskInnerRadius" -> Automatic,
  "DiskOuterRadius" -> 20.0,
  "EmissivityIndex" -> 3.0,
  "RestEnergy" -> 6.4,
  "EnergyRange" -> {0.15, 1.35},
  "Bins" -> 160,
  "Resolution" -> 220
};

BlackHoleSpectrum[spin_?NumericQ, opts : OptionsPattern[]] :=
  BlackHoleSpectrum[spin, 30.0, opts];

BlackHoleSpectrum[spin_?NumericQ, inclination_?NumericQ, opts : OptionsPattern[]] := Module[
  {fn = $libLineProfileFn, m, aStar, qStar, inc, diskInOpt, diskIn, diskOut, qIdx, e0, eRange, bins, res, props, raw},
  If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
  m = N[OptionValue["Mass"]];
  aStar = N[spin];
  qStar = N[OptionValue["Charge"]];
  inc = N[inclination];
  diskInOpt = OptionValue["DiskInnerRadius"];
  diskIn = If[diskInOpt === Automatic,
    props = BlackHoleProperties[m, aStar, qStar];
    If[!AssociationQ[props], Return[$Failed]];
    If[aStar >= 0.0, props["ProgradeISCO"], props["RetrogradeISCO"]],
    N[diskInOpt]
  ];
  diskOut = N[OptionValue["DiskOuterRadius"]];
  qIdx = N[OptionValue["EmissivityIndex"]];
  e0 = N[OptionValue["RestEnergy"]];
  eRange = OptionValue["EnergyRange"];
  bins = Round[OptionValue["Bins"]];
  res = Round[OptionValue["Resolution"]];
  raw = fn[m, aStar, qStar, inc, diskIn, diskOut, qIdx, bins, N[eRange[[1]]], N[eRange[[2]]], res];
  If[!MatrixQ[raw, NumericQ], Return[$Failed]];
  Transpose[{e0 * raw[[All, 1]], raw[[All, 2]]}]
];

Options[BlackHoleSpectrumPlot] = Join[
  Options[BlackHoleSpectrum],
  {
    ImageSize -> 560,
    Background -> RGBColor[0.03, 0.04, 0.08]
  }
];

BlackHoleSpectrumPlot[spin_?NumericQ, opts : OptionsPattern[]] :=
  BlackHoleSpectrumPlot[{spin}, 35.0, opts];

BlackHoleSpectrumPlot[spin_?NumericQ, inclination_?NumericQ, opts : OptionsPattern[]] :=
  BlackHoleSpectrumPlot[{spin}, inclination, opts];

BlackHoleSpectrumPlot[spins_List, inclination_?NumericQ, opts : OptionsPattern[]] := Module[
  {specOpts, curves, e0, palette, labels},
  specOpts = FilterRules[{opts}, Options[BlackHoleSpectrum]];
  curves = BlackHoleSpectrum[#, inclination, Sequence @@ specOpts] & /@ spins;
  e0 = N[OptionValue["RestEnergy"]];
  palette = {RGBColor[0.40, 0.88, 1.0], RGBColor[1.0, 0.68, 0.28], RGBColor[0.95, 0.42, 0.55], RGBColor[0.58, 0.92, 0.55]};
  labels = ("a* = " <> ToString[NumberForm[N[#], {3, 2}]]) & /@ spins;
  ListLinePlot[
    curves,
    PlotRange -> {{0.2 * e0, 1.25 * e0}, {0, 1.1}},
    PlotStyle -> Take[PadRight[palette, Length[spins], palette], Length[spins]],
    PlotLegends -> Placed[LineLegend[labels, LabelStyle -> Directive[White, 11]], {0.18, 0.78}],
    Epilog -> {
      Directive[GrayLevel[0.7, 0.55], Dashed, AbsoluteThickness[1.2]],
      Line[{{e0, 0}, {e0, 1.05}}]
    },
    Background -> OptionValue[Background],
    ImageSize -> OptionValue[ImageSize],
    Frame -> True,
    FrameStyle -> Directive[GrayLevel[0.7], 11],
    FrameLabel -> {"Observed Energy (keV)", "Normalized Line Flux"},
    PlotLabel -> Style["Relativistic Fe K\[Alpha] Line Profile (i = " <> ToString[Round[inclination]] <> "\[Degree])", White, 13, Bold]
  ]
];

Options[TraceTidalDisruption] = {
  "StarRadius" -> 0.75,
  "Particles" -> 180,
  "Snapshots" -> 48,
  "StepsPerSnapshot" -> 28,
  "StepSize" -> 0.35
};

TraceTidalDisruption[mass_?NumericQ, spin_?NumericQ, r0_?NumericQ, theta0_?NumericQ, vr0_?NumericQ, vtheta0_?NumericQ, vphi0_?NumericQ, opts : OptionsPattern[]] :=
  Module[{fn = $libTraceTidalFn, sr, np, ns, sps, dt},
    If[fn === $Failed, Message[EventHorizonLibraryVersion::nolib, $SystemID]; Return[$Failed]];
    sr = N[OptionValue["StarRadius"]];
    np = Round[OptionValue["Particles"]];
    ns = Round[OptionValue["Snapshots"]];
    sps = Round[OptionValue["StepsPerSnapshot"]];
    dt = N[OptionValue["StepSize"]];
    fn[N[mass], N[spin], N[r0], N[theta0], N[vr0], N[vtheta0], N[vphi0], sr, np, ns, sps, dt]
  ];

Options[BlackHoleTidalPlot3D] = Join[
  Options[TraceTidalDisruption],
  {
    "Snapshot" -> -1,
    ImageSize -> 560,
    ViewPoint -> {2.2, -1.9, 1.15},
    Background -> RGBColor[0.03, 0.04, 0.08]
  }
];

BlackHoleTidalPlot3D[mass_?NumericQ, spin_?NumericQ, r0_?NumericQ, theta0_?NumericQ, vr0_?NumericQ, vtheta0_?NumericQ, vphi0_?NumericQ, opts : OptionsPattern[]] :=
  Module[{m = N[mass], aStar = N[spin], a, props, rPlus, cloudSeq, snapOpt, snapIdx, cloud, ergoMesh},
    cloudSeq = TraceTidalDisruption[m, aStar, r0, theta0, vr0, vtheta0, vphi0, FilterRules[{opts}, Options[TraceTidalDisruption]]];
    If[!ArrayQ[cloudSeq, 3], Return[$Failed]];
    snapOpt = OptionValue["Snapshot"];
    snapIdx = If[snapOpt === All, All, If[snapOpt < 0, Length[cloudSeq] + snapOpt + 1, Round[snapOpt]]];
    cloud = If[snapIdx === All, Flatten[cloudSeq, 1], cloudSeq[[Clip[snapIdx, {1, Length[cloudSeq]}]]]];
    a = aStar * m;
    props = BlackHoleProperties[m, aStar];
    rPlus = props["OuterHorizon"];
    ergoMesh = ParametricPlot3D[
      With[{re = m + Sqrt[Max[0.0, m^2 - a^2 * Cos[th]^2]]},
        {Sqrt[re^2 + a^2] * Sin[th] * Cos[ph], Sqrt[re^2 + a^2] * Sin[th] * Sin[ph], re * Cos[th]}
      ],
      {th, 0.02, Pi - 0.02}, {ph, 0, 2 * Pi},
      Mesh -> None, PlotPoints -> 22,
      PlotStyle -> Directive[RGBColor[0.45, 0.72, 1.0], Opacity[0.24], Specularity[White, 20]]
    ];
    Show[
      ergoMesh,
      Graphics3D[{
        {Directive[Black], Sphere[{0, 0, 0}, rPlus]},
        {Directive[RGBColor[1.0, 0.72, 0.25], PointSize[0.011]], Point[cloud]}
      }],
      PlotRange -> All,
      Boxed -> False,
      Axes -> False,
      Background -> OptionValue[Background],
      ViewPoint -> OptionValue[ViewPoint],
      ImageSize -> OptionValue[ImageSize],
      Lighting -> "Neutral"
    ]
  ];

Options[BinaryBlackHoleWaveform] = {
  "Distance" -> 410.0,
  "Inclination" -> 30.0,
  "Duration" -> 1.2,
  "SampleRate" -> 4096
};

BinaryBlackHoleWaveform[m1_?NumericQ, m2_?NumericQ, opts : OptionsPattern[]] := Module[
  {fn = $libBinaryWaveformFn, metaFn = $libBinaryWaveformMetaFn, d, inc, dur, sr, raw, meta},
  If[fn === $Failed || metaFn === $Failed,
    Message[EventHorizonLibraryVersion::nolib, $SystemID];
    Return[$Failed]
  ];
  d = N[OptionValue["Distance"]];
  inc = N[OptionValue["Inclination"]];
  dur = N[OptionValue["Duration"]];
  sr = N[OptionValue["SampleRate"]];
  raw = fn[N[m1], N[m2], d, inc, dur, sr];
  meta = metaFn[N[m1], N[m2], d, inc, dur, sr];
  If[!MatrixQ[raw, NumericQ] || !ListQ[meta] || Length[meta] != 6, Return[$Failed]];
  <|
    "Time" -> raw[[All, 1]],
    "HPlus" -> raw[[All, 2]],
    "HCross" -> raw[[All, 3]],
    "Frequency" -> raw[[All, 4]],
    "SampleRate" -> sr,
    "ChirpMass" -> meta[[1]],
    "FinalMass" -> meta[[2]],
    "FinalSpin" -> meta[[3]],
    "RingdownFrequency" -> meta[[4]],
    "RingdownDampingTime" -> meta[[5]],
    "PeakStrain" -> meta[[6]]
  |>
];

Options[BinaryBlackHoleAudio] = Join[
  Options[BinaryBlackHoleWaveform],
  {
    "PitchShift" -> 1.0,
    "Polarization" -> "Plus"
  }
];

BinaryBlackHoleAudio[m1_?NumericQ, m2_?NumericQ, opts : OptionsPattern[]] := Module[
  {wf, pol, samples, peak, pitch, sr},
  wf = BinaryBlackHoleWaveform[m1, m2, FilterRules[{opts}, Options[BinaryBlackHoleWaveform]]];
  If[!AssociationQ[wf], Return[$Failed]];
  pol = OptionValue["Polarization"];
  samples = If[pol === "Cross", wf["HCross"], wf["HPlus"]];
  peak = Max[Abs[samples], 10^-30];
  pitch = N[OptionValue["PitchShift"]];
  sr = Round[Max[800, Min[96000, wf["SampleRate"] * pitch]]];
  Audio[0.85 * (samples / peak), SampleRate -> sr]
];

Options[BinaryBlackHoleWaveformPlot] = Join[
  Options[BinaryBlackHoleWaveform],
  {
    ImageSize -> 580,
    Background -> RGBColor[0.03, 0.04, 0.08]
  }
];

BinaryBlackHoleWaveformPlot[m1_?NumericQ, m2_?NumericQ, opts : OptionsPattern[]] := Module[
  {wf, t, hp, hx, freq, scale, hpPlot, fPlot, bg, imgW},
  wf = BinaryBlackHoleWaveform[m1, m2, FilterRules[{opts}, Options[BinaryBlackHoleWaveform]]];
  If[!AssociationQ[wf], Return[$Failed]];
  t = wf["Time"];
  scale = 10^21;
  hp = Transpose[{t, wf["HPlus"] * scale}];
  hx = Transpose[{t, wf["HCross"] * scale}];
  freq = Transpose[{t, wf["Frequency"]}];
  bg = OptionValue[Background];
  imgW = OptionValue[ImageSize];
  hpPlot = ListLinePlot[
    {hp, hx},
    PlotStyle -> {
      Directive[RGBColor[0.40, 0.88, 1.0], AbsoluteThickness[1.5]],
      Directive[RGBColor[1.0, 0.65, 0.28], Opacity[0.75], AbsoluteThickness[1.1]]
    },
    Frame -> True,
    FrameStyle -> Directive[GrayLevel[0.7], 10],
    FrameLabel -> {None, "Strain (10^-21)"},
    PlotLabel -> Style[
      "Gravitational-Wave Merger (" <> ToString[Round[m1]] <> "+" <> ToString[Round[m2]] <>
      " Msun, f_QNM = " <> ToString[Round[wf["RingdownFrequency"]]] <> " Hz)",
      White, 12, Bold
    ],
    Background -> bg,
    ImageSize -> {imgW, Round[0.38 * imgW]},
    AspectRatio -> 0.35
  ];
  fPlot = ListLinePlot[
    freq,
    PlotStyle -> Directive[RGBColor[0.65, 0.92, 0.55], AbsoluteThickness[1.6]],
    Frame -> True,
    FrameStyle -> Directive[GrayLevel[0.7], 10],
    FrameLabel -> {"Time (s)", "f_GW (Hz)"},
    Background -> bg,
    ImageSize -> {imgW, Round[0.28 * imgW]},
    AspectRatio -> 0.25
  ];
  Column[{hpPlot, fPlot}, Spacings -> 0.2, Background -> bg]
];

$blackHoleCatalog = <|
  "M87*" -> <|
    "MassSolar" -> 6.5 * 10^9,
    "DistanceMeters" -> 16.8 * 3.0856775814913673 * 10^22,
    "DistanceQuantity" -> Quantity[16.8, "Megaparsecs"],
    "Spin" -> 0.90,
    "Inclination" -> 73.0,
    "Jets" -> 1.4,
    "Description" -> "Supermassive black hole at the core of elliptical galaxy M87 (EHT 2019 target)."
  |>,
  "SagittariusA*" -> <|
    "MassSolar" -> 4.154 * 10^6,
    "DistanceMeters" -> 8178.0 * 3.0856775814913673 * 10^16,
    "DistanceQuantity" -> Quantity[8.178, "Kiloparsecs"],
    "Spin" -> 0.70,
    "Inclination" -> 62.0,
    "Jets" -> 0.0,
    "Description" -> "Supermassive black hole at the Galactic Center of the Milky Way (EHT 2022 target)."
  |>,
  "CygnusX1" -> <|
    "MassSolar" -> 21.2,
    "DistanceMeters" -> 2220.0 * 3.0856775814913673 * 10^16,
    "DistanceQuantity" -> Quantity[2.22, "Kiloparsecs"],
    "Spin" -> 0.98,
    "Inclination" -> 27.5,
    "Jets" -> 0.9,
    "Description" -> "Fast-spinning stellar-mass X-ray binary black hole in Cygnus."
  |>,
  "GW150914" -> <|
    "MassSolar" -> 61.9,
    "DistanceMeters" -> 410.0 * 3.0856775814913673 * 10^22,
    "DistanceQuantity" -> Quantity[410.0, "Megaparsecs"],
    "Spin" -> 0.686,
    "Inclination" -> 30.0,
    "Jets" -> 0.0,
    "Description" -> "First directly detected binary black hole merger remnant (LIGO, September 14, 2015)."
  |>,
  "TON618" -> <|
    "MassSolar" -> 4.0 * 10^10,
    "DistanceMeters" -> 5.6 * 10^9 * 3.0856775814913673 * 10^16,
    "DistanceQuantity" -> Quantity[5.6, "Gigaparsecs"],
    "Spin" -> 0.92,
    "Inclination" -> 22.0,
    "Jets" -> 1.8,
    "Description" -> "Hyperluminous quasar hosting one of the most massive black holes known."
  |>,
  "Gargantua" -> <|
    "MassSolar" -> 1.0 * 10^8,
    "DistanceMeters" -> 1.0 * 3.0856775814913673 * 10^22,
    "DistanceQuantity" -> Quantity[100.0, "Megaparsecs"],
    "Spin" -> 0.998,
    "Inclination" -> 4.5,
    "Jets" -> 0.0,
    "Description" -> "Near-extremal spinning supermassive black hole (a* = 0.998) viewed nearly edge-on."
  |>
|>;

BlackHolePreset[] := Keys[$blackHoleCatalog];

BlackHolePreset[name_String] := Module[
  {canon, entry, gsi = 6.67430*^-11, csi = 2.99792458*^8, msun = 1.98847*^30, hbar = 1.054571817*^-34, kb = 1.380649*^-23, mSol, aStar, rGm, props, rPlus, rISCO, shadowMicroAs, periodSec, tHawking, periodQty},
  canon = Replace[name, {"SgrA*" -> "SagittariusA*", "CygX1" -> "CygnusX1"}];
  If[!KeyExistsQ[$blackHoleCatalog, canon], Return[$Failed]];
  entry = $blackHoleCatalog[canon];
  mSol = entry["MassSolar"];
  aStar = entry["Spin"];
  rGm = gsi * mSol * msun / csi^2;
  props = BlackHoleProperties[1.0, aStar];
  rPlus = props["OuterHorizon"] * rGm;
  rISCO = props["ProgradeISCO"] * rGm;
  shadowMicroAs = (2.0 * props["CriticalImpactParameter"] * rGm / entry["DistanceMeters"]) * (180.0 * 3600.0 * 10^6 / Pi);
  periodSec = 2.0 * Pi * (rGm / csi) * (props["ProgradeISCO"]^(3/2) + aStar);
  tHawking = ((hbar * csi^3) / (8.0 * Pi * gsi * (mSol * msun) * kb)) *
    ((2.0 * Sqrt[Max[0.0, 1.0 - aStar^2]]) / (1.0 + Sqrt[Max[0.0, 1.0 - aStar^2]]));
  periodQty = Which[
    periodSec > 86400.0, Quantity[periodSec / 86400.0, "Days"],
    periodSec > 3600.0, Quantity[periodSec / 3600.0, "Hours"],
    True, Quantity[periodSec, "Seconds"]
  ];
  <|
    "Name" -> canon,
    "Description" -> entry["Description"],
    "Mass" -> Quantity[mSol, "SolarMass"],
    "Distance" -> entry["DistanceQuantity"],
    "Spin" -> aStar,
    "SchwarzschildRadius" -> Quantity[2.0 * rGm / 1000.0, "Kilometers"],
    "OuterHorizonRadius" -> Quantity[rPlus / 1000.0, "Kilometers"],
    "ISCORadius" -> Quantity[rISCO / 1000.0, "Kilometers"],
    "ISCOOrbitalPeriod" -> periodQty,
    "ShadowAngularDiameter" -> Quantity[shadowMicroAs, "Microarcseconds"],
    "HawkingTemperature" -> Quantity[tHawking, "Kelvins"],
    "RenderOptions" -> {
      "Spin" -> aStar,
      "Inclination" -> entry["Inclination"],
      "Jets" -> entry["Jets"],
      "CameraDistance" -> 18.0
    }
  |>
];

BlackHolePreset[name_String, prop_String] := Lookup[BlackHolePreset[name], prop, Missing["KeyAbsent", prop]];

Options[BlackHoleEmbeddingPlot3D] = {
  "Type" -> "Flamm",
  "Mass" -> 1.0,
  "Spin" -> 0.0,
  "Charge" -> 0.0,
  "MaxRadius" -> 12.0,
  ImageSize -> 560,
  ViewPoint -> {2.2, -2.0, 1.1},
  Background -> RGBColor[0.03, 0.04, 0.08]
};

BlackHoleEmbeddingPlot3D[opts : OptionsPattern[]] := Module[
  {type, m, aStar, qStar, rMax, props, rPlus, rPh, rISCO, a, zFun, zR, surf, ring, nMu, dMu, mus, rhos, drho, zs, dz2, polys, kVal, normK, colorAt},
  type = OptionValue["Type"];
  m = N[OptionValue["Mass"]];
  aStar = N[OptionValue["Spin"]];
  qStar = N[OptionValue["Charge"]];
  rMax = N[OptionValue["MaxRadius"]];
  props = BlackHoleProperties[m, aStar, qStar];
  If[!AssociationQ[props], Return[$Failed]];
  rPlus = props["OuterHorizon"];
  rPh = props["ProgradePhotonOrbit"];
  rISCO = props["ProgradeISCO"];

  If[type === "KerrHorizon",
    a = aStar * m;
    nMu = 44;
    dMu = 1.98 / (2 * nMu);
    mus = Range[0.0, 0.99, dMu];
    rhos = ((rPlus^2 + a^2) / Sqrt[rPlus^2 + a^2 * mus^2]) * Sqrt[1.0 - mus^2];
    zs = ConstantArray[0.0, Length[mus]];
    Do[
      drho = (rhos[[i]] - rhos[[i - 1]]) / dMu;
      dz2 = Max[0.0, ((rPlus^2 + a^2 * mus[[i]]^2) / (1.0 - mus[[i]]^2)) - drho^2];
      zs[[i]] = zs[[i - 1]] + dMu * Sqrt[dz2],
      {i, 2, Length[mus]}
    ];
    mus = Join[Reverse[-mus[[2 ;; All]]], mus];
    rhos = Join[Reverse[rhos[[2 ;; All]]], rhos];
    zs = Join[Reverse[-zs[[2 ;; All]]], zs];
    kVal[mu_] := ((rPlus^2 + a^2) * (rPlus^2 - 3.0 * a^2 * mu^2)) / (rPlus^2 + a^2 * mu^2)^3;
    colorAt[mu_] := With[{k = kVal[mu] * m^2},
      If[k < 0.0,
        Blend[{RGBColor[0.95, 0.22, 0.35], RGBColor[1.0, 0.55, 0.30]}, Clip[1.0 + k / 0.35, {0.0, 1.0}]],
        Blend[{RGBColor[1.0, 0.55, 0.30], RGBColor[0.38, 0.80, 1.0]}, Clip[k / 0.35, {0.0, 1.0}]]
      ]
    ];
    With[{nPhi = 48, dPhi = 2.0 * Pi / 48},
      polys = Table[
        With[{p0 = (j - 1) * dPhi, p1 = j * dPhi, c = colorAt[0.5 * (mus[[i]] + mus[[i + 1]])]},
          {
            EdgeForm[Directive[GrayLevel[0.12, 0.35]]],
            c,
            Polygon[{
              {rhos[[i]] * Cos[p0], rhos[[i]] * Sin[p0], zs[[i]]},
              {rhos[[i]] * Cos[p1], rhos[[i]] * Sin[p1], zs[[i]]},
              {rhos[[i + 1]] * Cos[p1], rhos[[i + 1]] * Sin[p1], zs[[i + 1]]},
              {rhos[[i + 1]] * Cos[p0], rhos[[i + 1]] * Sin[p0], zs[[i + 1]]}
            }]
          }
        ],
        {i, 1, Length[mus] - 1}, {j, 1, nPhi}
      ]
    ];
    Return[
      Graphics3D[
        {
          polys,
          {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.65], AbsoluteThickness[1.4]], Line[{{0, 0, -2.2 * m}, {0, 0, 2.2 * m}}]}
        },
        Boxed -> False, Axes -> False,
        PlotRange -> {{-2.6 * m, 2.6 * m}, {-2.6 * m, 2.6 * m}, {-2.3 * m, 2.3 * m}},
        Background -> OptionValue[Background],
        ViewPoint -> OptionValue[ViewPoint],
        ImageSize -> OptionValue[ImageSize],
        Lighting -> "Neutral"
      ]
    ]
  ];

  (* Flamm's paraboloid for Schwarzschild or charged Reissner-Nordstrom using singularity-free u = Sqrt[r - rPlus] *)
  Module[{nr = 44, q2 = (qStar * m)^2, rMinus = props["InnerHorizon"], uMax, us, integrand, zVals, rs, zMax, nPhi = 48, dPhi, zAtR},
    uMax = Sqrt[Max[0.01, rMax - rPlus]];
    us = Range[0.0, uMax, uMax / (nr - 1)];
    rs = rPlus + us^2;
    integrand[u_] := With[{rp = rPlus + u^2},
      2.0 * Sqrt[Max[0.0, 2.0 * m * rp - q2] / Max[10^-9, rp - rMinus]]
    ];
    zVals = ConstantArray[0.0, nr];
    Do[
      zVals[[i]] = zVals[[i - 1]] + 0.5 * (us[[i]] - us[[i - 1]]) * (integrand[us[[i - 1]]] + integrand[us[[i]]]),
      {i, 2, nr}
    ];
    zAtR = Interpolation[Transpose[{rs, zVals}], InterpolationOrder -> 1];
    zMax = Max[zVals, 1.0];
    dPhi = 2.0 * Pi / nPhi;
    polys = Table[
      With[{p0 = (j - 1) * dPhi, p1 = j * dPhi, col = Blend[{RGBColor[1.0, 0.45, 0.18], RGBColor[0.32, 0.78, 1.0]}, (i - 1) / (nr - 1)]},
        {
          EdgeForm[Directive[GrayLevel[0.15, 0.3]]],
          col,
          Polygon[{
            {rs[[i]] * Cos[p0], rs[[i]] * Sin[p0], zVals[[i]]},
            {rs[[i]] * Cos[p1], rs[[i]] * Sin[p1], zVals[[i]]},
            {rs[[i + 1]] * Cos[p1], rs[[i + 1]] * Sin[p1], zVals[[i + 1]]},
            {rs[[i + 1]] * Cos[p0], rs[[i + 1]] * Sin[p0], zVals[[i + 1]]}
          }]
        }
      ],
      {i, 1, nr - 1}, {j, 1, nPhi}
    ];
    ring[r_, col_] := With[{z = zAtR[Clip[r, {First[rs], Last[rs]}]] + 0.03 * m},
      {Directive[col, AbsoluteThickness[2.0]], Line[Table[{r * Cos[ph], r * Sin[ph], z}, {ph, 0, 2 * Pi, 2 * Pi / 72}]]}
    ];
    Graphics3D[
      {
        polys,
        ring[rPlus, White],
        If[rPh <= rMax, ring[rPh, RGBColor[1.0, 0.85, 0.30]], {}],
        If[rISCO <= rMax, ring[rISCO, RGBColor[1.0, 0.48, 0.25]], {}]
      },
      Boxed -> False, Axes -> False,
      PlotRange -> {{-rMax, rMax}, {-rMax, rMax}, {0, zMax * 1.15}},
      Background -> OptionValue[Background],
      ViewPoint -> OptionValue[ViewPoint],
      ImageSize -> OptionValue[ImageSize],
      Lighting -> "Neutral"
    ]
  ]
];

End[];

EndPackage[];
