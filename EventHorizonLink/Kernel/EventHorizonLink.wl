(* ::Package:: *)

BeginPackage["ArnoudBuzing`EventHorizonLink`"];

EventHorizonLibraryVersion::usage =
  "EventHorizonLibraryVersion[] returns the version integer of the loaded EventHorizonLink simulation engine.";

BlackHoleProperties::usage =
  "BlackHoleProperties[mass] returns an Association of characteristic Schwarzschild radii in geometric units (G = c = 1).\n" <>
  "BlackHoleProperties[mass, spin] returns characteristic Kerr black hole radii for dimensionless spin a* in [-1, 1].";

TraceNullGeodesic::usage =
  "TraceNullGeodesic[mass, impactParameter] integrates an equatorial Schwarzschild null geodesic starting at {-startX, impactParameter} and returns a list of {x, y} points.";

BlackHoleGeodesicPlot::usage =
  "BlackHoleGeodesicPlot[mass] plots a bundle of lensed null geodesics bending around a Schwarzschild black hole.\n" <>
  "BlackHoleGeodesicPlot[mass, impactParameters] plots null geodesics for the specified list of impact parameters.";

TraceMassiveOrbit::usage =
  "TraceMassiveOrbit[mass, r0, vr0, vphi0] integrates an equatorial Schwarzschild timelike (massive-particle) orbit starting at {r0, 0} with proper-time velocity {vr0, vphi0}, returning a list of {x, y} points.";

BlackHoleOrbitPlot::usage =
  "BlackHoleOrbitPlot[mass, r0, vr0, vphi0] plots a relativistic massive-particle orbit (perihelion precession, zoom-whirl, or plunge) around a Schwarzschild black hole.";

BlackHoleRender::usage =
  "BlackHoleRender[] renders a relativistic raytraced Image of a Schwarzschild or rotating Kerr black hole with a glowing Doppler-beamed accretion disk. Use \"Spin\" -> a* (in (-1, 1)) for Kerr spacetime.";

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

EventHorizonLibraryVersion::nolib = "The native EventHorizonLink simulation library could not be found for `1`.";

EventHorizonLibraryVersion[] := Module[{fn = $libVersionFn},
  If[fn === $Failed,
    Message[EventHorizonLibraryVersion::nolib, $SystemID];
    Return[$Failed]
  ];
  fn[]
];

BlackHoleProperties::badargs = "Mass must be positive and dimensionless spin must lie in [-1, 1].";

BlackHoleProperties[mass_?NumericQ] := BlackHoleProperties[mass, 0.0];

BlackHoleProperties[mass_?NumericQ, spin_?NumericQ] := Module[{fn = $libPropertiesFn, m, a, vals},
  If[fn === $Failed,
    Message[EventHorizonLibraryVersion::nolib, $SystemID];
    Return[$Failed]
  ];
  m = N[mass];
  a = N[spin];
  If[!NumericQ[m] || m <= 0 || !NumericQ[a] || Abs[a] > 1.0,
    Message[BlackHoleProperties::badargs];
    Return[$Failed]
  ];
  vals = fn[m, a];
  If[!ListQ[vals] || Length[vals] != 10, Return[$Failed]];
  <|
    "Mass" -> vals[[1]],
    "Spin" -> vals[[2]],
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

Options[BlackHoleRender] = {
  ImageSize -> {640, 360},
  "Mass" -> 1.0,
  "Spin" -> 0.0,
  "Metric" -> Automatic,
  "CameraDistance" -> 18.0,
  "Inclination" -> 14.0,
  "DiskInnerRadius" -> Automatic,
  "DiskOuterRadius" -> 16.0,
  "FieldOfView" -> 45.0,
  "AccretionDisk" -> True,
  "DiskPhase" -> 0.0,
  "HotSpot" -> 0.0,
  "BackgroundImage" -> None
};

BlackHoleRender::badspin = "Dimensionless spin `1` must lie strictly inside (-0.9999, 0.9999) for Kerr raytracing.";
BlackHoleRender::badbg = "BackgroundImage must be None or an Image.";

toBackgroundTensor[None] := {{{0.0, 0.0, 0.0}}};
toBackgroundTensor[img_?ImageQ] := Module[{rgb},
  rgb = ColorConvert[RemoveAlphaChannel[img], "RGB"];
  Developer`ToPackedArray[N[ImageData[rgb, "Real"]], Real]
];
toBackgroundTensor[_] := $Failed;

BlackHoleRender[opts : OptionsPattern[]] := Module[
  {size, width, height, mass, spin, metric, useKerr, camDist, inc, diskInOpt, diskIn, diskOut, fov, showDisk, diskPhase, hotSpot, bgOpt, bgTensor, props, fn, raw},
  size = OptionValue[ImageSize];
  {width, height} = If[ListQ[size] && Length[size] == 2, Round[size], {Round[size], Round[size * 9 / 16]}];
  mass = N[OptionValue["Mass"]];
  spin = N[OptionValue["Spin"]];
  metric = OptionValue["Metric"];
  useKerr = Switch[metric,
    "Kerr", True,
    "Schwarzschild", False,
    _, spin != 0.0
  ];
  If[useKerr && (!NumericQ[spin] || Abs[spin] >= 0.9999),
    Message[BlackHoleRender::badspin, spin];
    Return[$Failed]
  ];
  camDist = N[OptionValue["CameraDistance"]];
  inc = N[OptionValue["Inclination"]];
  diskInOpt = OptionValue["DiskInnerRadius"];
  diskIn = If[diskInOpt === Automatic,
    props = BlackHoleProperties[mass, If[useKerr, spin, 0.0]];
    If[!AssociationQ[props], Return[$Failed]];
    If[spin >= 0.0, props["ProgradeISCO"], props["RetrogradeISCO"]],
    N[diskInOpt]
  ];
  diskOut = N[OptionValue["DiskOuterRadius"]];
  fov = N[OptionValue["FieldOfView"]];
  showDisk = If[TrueQ[OptionValue["AccretionDisk"]], 1, 0];
  diskPhase = N[OptionValue["DiskPhase"]];
  hotSpot = N[OptionValue["HotSpot"]];
  bgOpt = OptionValue["BackgroundImage"];
  bgTensor = toBackgroundTensor[bgOpt];
  If[bgTensor === $Failed,
    Message[BlackHoleRender::badbg];
    Return[$Failed]
  ];

  If[useKerr,
    fn = $libRenderKerrBlackHoleExFn;
    If[fn === $Failed,
      Message[EventHorizonLibraryVersion::nolib, $SystemID];
      Return[$Failed]
    ];
    raw = fn[width, height, mass, spin, camDist, inc, diskIn, diskOut, fov, showDisk, diskPhase, hotSpot, bgTensor],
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

End[];

EndPackage[];
