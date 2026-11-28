(* ::Package:: *)

(* Renders 6 seamless looping black hole animation frame sequences (72 frames each, 576x324)
   into build/frames/<slug>/frame_XXXX.png for H.264 MP4 encoding via scripts/encode_videos.sh. *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

framesRoot = FileNameJoin[{Directory[], "build", "frames"}];
If[!DirectoryQ[framesRoot], CreateDirectory[framesRoot]];

nFrames = 72; (* 3.0 seconds at 24 fps *)
imgW = 576;
imgH = 324;

pad4[i_Integer] := IntegerString[i, 10, 4];

onlyTargets = If[Length[$CommandLine] > 3, Drop[$CommandLine, 3], {}];

renderSequence[name_String, frameFn_] := Module[{dir, t0},
  If[Length[onlyTargets] > 0 && !MemberQ[onlyTargets, name], Return[]];
  dir = FileNameJoin[{framesRoot, name}];
  If[DirectoryQ[dir], DeleteDirectory[dir, DeleteContents -> True]];
  CreateDirectory[dir];
  Print["Rendering ", name, " (", nFrames, " frames)..."];
  t0 = AbsoluteTime[];
  Do[
    With[{img = frameFn[k, nFrames]},
      Export[FileNameJoin[{dir, "frame_" <> pad4[k] <> ".png"}], img]
    ],
    {k, 1, nFrames}
  ];
  Print["  Finished ", name, " in ", Round[AbsoluteTime[] - t0, 0.1], " s"];
];

(* Helper: build an equirectangular skybox with a movable bright galaxy at horizontal angle xGal *)
makeSkybox[xGal_?NumericQ, yGal_?NumericQ] := Rasterize[
  Graphics[
    {
      {RGBColor[0.03, 0.05, 0.12], Rectangle[{0, 0}, {360, 180}]},
      (* Subtle galactic band *)
      Table[
        {RGBColor[0.14, 0.22, 0.44, 0.16], Disk[{x, 90 + 22 * Sin[(x - xGal) * Degree]}, 16]},
        {x, 0, 360, 15}
      ],
      (* Celestial coordinate grid *)
      {Directive[RGBColor[0.32, 0.62, 0.95], Opacity[0.50], AbsoluteThickness[1.0]],
        Table[Line[{{x, 0}, {x, 180}}], {x, 0, 360, 15}],
        Table[Line[{{0, y}, {360, y}}], {y, 15, 165, 15}]
      },
      {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.65], AbsoluteThickness[1.4]],
        Line[{{0, 90}, {360, 90}}]
      },
      (* Drifting bright galaxy (wrapped mod 360 for seamless transitions) *)
      Table[
        With[{xg = Mod[xGal, 360] + shift},
          {
            {RGBColor[1.0, 0.52, 0.22, 0.32], Disk[{xg, yGal}, 12]},
            {RGBColor[1.0, 0.82, 0.48, 0.72], Disk[{xg, yGal}, 5.5]},
            {RGBColor[1.0, 0.98, 0.90, 1.0], Disk[{xg, yGal}, 2.4]}
          }
        ],
        {shift, {-360, 0, 360}}
      ],
      (* Secondary cyan nebula offset from galaxy *)
      Table[
        With[{xc = Mod[xGal + 22, 360] + shift},
          {
            {RGBColor[0.30, 0.85, 1.0, 0.50], Disk[{xc, yGal + 10}, 5.0]},
            {RGBColor[0.85, 0.98, 1.0, 0.90], Disk[{xc, yGal + 10}, 1.8]}
          }
        ],
        {shift, {-360, 0, 360}}
      ]
    },
    PlotRange -> {{0, 360}, {0, 180}},
    PlotRangePadding -> 0,
    ImagePadding -> 0,
    AspectRatio -> 1/2
  ],
  RasterSize -> {640, 320},
  ImageSize -> {640, 320}
];

(* 1. Kerr Spin-Up: a* smoothly oscillates from -0.98 -> +0.98 -> -0.98 *)
renderSequence["kerr_spin_up", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, spin},
    spin = 0.98 * Sin[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> spin,
      "Metric" -> "Kerr",
      "Inclination" -> 11.0,
      "CameraDistance" -> 16.5
    ]
  ]
]];

(* 2. Polar-to-Equatorial Orbit: inclination sweeps 80 deg -> 2 deg -> 80 deg *)
renderSequence["inclination_flyby", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, inc},
    inc = 41.0 + 39.0 * Cos[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.95,
      "Inclination" -> inc,
      "CameraDistance" -> 17.0
    ]
  ]
]];

(* 3. Approaching the Event Horizon: camera zooms 30M -> 6.8M -> 30M *)
renderSequence["camera_plunge", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, dist},
    dist = 18.4 + 11.6 * Cos[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.96,
      "Inclination" -> 11.0,
      "CameraDistance" -> dist
    ]
  ]
]];

(* 4. Einstein Ring Transit: galaxy drifts smoothly across center behind Schwarzschild BH *)
renderSequence["einstein_ring_transit", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, xGal, sky},
    xGal = 180.0 + 34.0 * Sin[phase];
    sky = makeSkybox[xGal, 90.0];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.0,
      "Inclination" -> 0.0,
      "CameraDistance" -> 18.0,
      "AccretionDisk" -> False,
      "BackgroundImage" -> sky
    ]
  ]
]];

(* 5. Frame-Dragged Skybox around a Rapidly Rotating Kerr Black Hole *)
renderSequence["kerr_skybox_lensing", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, xGal, sky},
    xGal = 180.0 + 360.0 * (k - 1) / n;
    sky = makeSkybox[xGal, 90.0 + 8.0 * Sin[phase]];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.98,
      "Inclination" -> 12.0,
      "CameraDistance" -> 16.0,
      "AccretionDisk" -> True,
      "BackgroundImage" -> sky
    ]
  ]
]];

(* 6. Null Geodesic Capture Sweep: active ray sweeps across critical b_c = 3*Sqrt[3] M *)
baseRays = Table[
  With[{pts = TraceNullGeodesic[1.0, b]},
    {
      If[Abs[b] < 3.0 * Sqrt[3.0],
        Directive[RGBColor[1.0, 0.42, 0.22], Opacity[0.22], AbsoluteThickness[1.0]],
        Directive[RGBColor[0.45, 0.82, 1.0], Opacity[0.22], AbsoluteThickness[1.0]]
      ],
      Line[pts]
    }
  ],
  {b, Join[Range[-11.0, -5.5, 1.1], {-4.0, -2.5, 2.5, 4.0}, Range[5.5, 11.0, 1.1]]}
];

renderSequence["geodesic_sweep", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, bVal, pts, captured, col, label, g},
    bVal = 6.2 + 4.8 * Cos[phase]; (* sweeps 11.0 -> 1.4 -> 11.0 across b_c = 5.196 *)
    pts = TraceNullGeodesic[1.0, bVal, "StartX" -> 28.0, "MaxSteps" -> 3000, "StepSize" -> 0.16];
    captured = Abs[bVal] < 3.0 * Sqrt[3.0];
    col = If[captured, RGBColor[1.0, 0.45, 0.18], RGBColor[0.35, 0.92, 1.0]];
    label = "b = " <> ToString[NumberForm[bVal, {4, 2}]] <> " M   (" <>
      If[captured, "Captured", "Deflected"] <> ")";
    g = Graphics[
      Join[
        baseRays,
        {
          {Directive[RGBColor[0.95, 0.78, 0.35], Dashed, Opacity[0.8], AbsoluteThickness[1.2]], Circle[{0, 0}, 3.0]},
          {Directive[RGBColor[0.65, 0.72, 0.85], Dotted, Opacity[0.55], AbsoluteThickness[1.0]], Circle[{0, 0}, 6.0]},
          {Directive[col, AbsoluteThickness[2.6]], Line[pts]},
          {Directive[White, PointSize[0.015]], Point[First[pts]]},
          {Directive[Black, EdgeForm[Directive[RGBColor[1.0, 0.65, 0.3], AbsoluteThickness[1.5]]]], Disk[{0, 0}, 2.0]},
          Inset[Style[label, col, 13, Bold, FontFamily -> "Helvetica"], {-19.5, 10.2}, {-1, 0}]
        }
      ],
      PlotRange -> {{-21.0, 21.0}, {-11.8, 11.8}},
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImagePadding -> 0,
      PlotRangePadding -> 0,
      AspectRatio -> imgH / imgW
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* Helper: high-contrast spherical checkerboard skybox with horizontal phase shift *)
makeCheckerSkybox[xShift_?NumericQ] := Rasterize[
  Graphics[
    Join[
      {{RGBColor[0.04, 0.06, 0.14], Rectangle[{0, 0}, {360, 180}]}},
      Flatten[
        Table[
          If[EvenQ[ix + iy],
            {
              RGBColor[0.14, 0.28, 0.56],
              Rectangle[{Mod[ix * 15 + xShift, 360], iy * 15}, {Mod[ix * 15 + xShift, 360] + 15, iy * 15 + 15}],
              Rectangle[{Mod[ix * 15 + xShift, 360] - 360, iy * 15}, {Mod[ix * 15 + xShift, 360] - 345, iy * 15 + 15}]
            },
            {}
          ],
          {ix, 0, 23}, {iy, 0, 11}
        ],
        2
      ],
      {
        {Directive[RGBColor[1.0, 0.72, 0.28], AbsoluteThickness[2.2]], Line[{{0, 90}, {360, 90}}]},
        {Directive[RGBColor[0.35, 0.90, 1.0], AbsoluteThickness[1.8]],
          Line[{{Mod[180 + xShift, 360], 0}, {Mod[180 + xShift, 360], 180}}],
          Line[{{Mod[xShift, 360], 0}, {Mod[xShift, 360], 180}}]
        }
      }
    ],
    PlotRange -> {{0, 360}, {0, 180}},
    PlotRangePadding -> 0,
    ImagePadding -> 0,
    AspectRatio -> 1/2
  ],
  RasterSize -> {640, 320},
  ImageSize -> {640, 320}
];

(* 7. Growing Accretion Disk: DiskOuterRadius sweeps 5.5M -> 24M -> 5.5M around a* = 0.95 *)
renderSequence["disk_expansion", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, rOut},
    rOut = 14.75 - 9.25 * Cos[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.95,
      "Inclination" -> 16.0,
      "CameraDistance" -> 22.0,
      "DiskOuterRadius" -> rOut
    ]
  ]
]];

(* 8. Edge-On Kerr Shadow Flip: a* sweeps -0.99 <-> +0.99 at near-equatorial 2.5 deg *)
renderSequence["retrograde_vs_prograde", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, spin},
    spin = 0.99 * Sin[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> spin,
      "Metric" -> "Kerr",
      "Inclination" -> 2.5,
      "CameraDistance" -> 16.0
    ]
  ]
]];

(* 9. Relativistic Dolly Zoom (Vertigo Effect): distance & FOV move inversely *)
renderSequence["fov_dolly_zoom", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, u, dist, fov},
    u = 0.5 * (1.0 - Cos[phase]); (* 0 -> 1 -> 0 *)
    dist = 10.5 + 17.5 * u; (* 10.5M -> 28M -> 10.5M *)
    fov = 2.0 * ArcTan[5.8 / dist] / Degree; (* keeps shadow width nearly constant *)
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.92,
      "Inclination" -> 13.0,
      "CameraDistance" -> dist,
      "FieldOfView" -> fov
    ]
  ]
]];

(* 10. Kerr Checkerboard Lensing: drifting spherical checkerboard behind a* = 0.99 *)
renderSequence["checkerboard_lensing", Function[{k, n},
  Module[{xShift, sky},
    xShift = 30.0 * (k - 1) / n; (* periodic by 2 checkerboard tiles = 30 deg *)
    sky = makeCheckerSkybox[xShift];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.99,
      "Inclination" -> 4.0,
      "CameraDistance" -> 16.0,
      "AccretionDisk" -> False,
      "BackgroundImage" -> sky
    ]
  ]
]];

(* 11. Prograde (+0.98) vs Retrograde (-0.98) Side-by-Side Inclination Sweep *)
renderSequence["prograde_vs_retrograde_split", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, inc, leftImg, rightImg, halfW = imgW / 2, comp},
    inc = 35.0 + 30.0 * Cos[phase]; (* 65 deg -> 5 deg -> 65 deg *)
    leftImg = BlackHoleRender[
      ImageSize -> {halfW, imgH},
      "Spin" -> 0.98,
      "Inclination" -> inc,
      "CameraDistance" -> 17.5
    ];
    rightImg = BlackHoleRender[
      ImageSize -> {halfW, imgH},
      "Spin" -> -0.98,
      "Inclination" -> inc,
      "CameraDistance" -> 17.5
    ];
    comp = ImageAssemble[{{leftImg, rightImg}}];
    Rasterize[
      Show[
        comp,
        Epilog -> {
          {Directive[GrayLevel[0.7, 0.5], AbsoluteThickness[1.2]], Line[{{halfW, 0}, {halfW, imgH}}]},
          Inset[Style["Prograde  a* = +0.98  (ISCO = 1.61 M)", RGBColor[0.45, 0.88, 1.0], 11, Bold, FontFamily -> "Helvetica"], {halfW / 2, imgH - 16}],
          Inset[Style["Retrograde  a* = -0.98  (ISCO = 8.94 M)", RGBColor[1.0, 0.65, 0.35], 11, Bold, FontFamily -> "Helvetica"], {3 * halfW / 2, imgH - 16}]
        }
      ],
      RasterSize -> {imgW, imgH},
      ImageSize -> {imgW, imgH}
    ]
  ]
]];

(* 12. EHT Telescope Beam Resolution Comparison (M87*-like inclination 17 deg) *)
ehtBaseImg := ehtBaseImg = BlackHoleRender[
  ImageSize -> {imgW / 2, imgH},
  "Spin" -> 0.94,
  "Inclination" -> 17.0,
  "CameraDistance" -> 16.5
];

renderSequence["eht_telescope_blur", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, sigma, blurred, falseColor, halfW = imgW / 2, comp},
    sigma = 1.0 + 13.0 * (0.5 * (1.0 - Cos[phase])); (* 1 px -> 14 px -> 1 px *)
    blurred = GaussianFilter[ehtBaseImg, {3 * Ceiling[sigma], sigma}];
    falseColor = Colorize[ColorConvert[blurred, "Grayscale"], ColorFunction -> "SolarColors"];
    comp = ImageAssemble[{{ehtBaseImg, falseColor}}];
    Rasterize[
      Show[
        comp,
        Epilog -> {
          {Directive[GrayLevel[0.7, 0.5], AbsoluteThickness[1.2]], Line[{{halfW, 0}, {halfW, imgH}}]},
          Inset[Style["Relativistic Raytrace (a* = 0.94)", White, 11, Bold, FontFamily -> "Helvetica"], {halfW / 2, imgH - 16}],
          Inset[Style["VLBI Beam Blur  (\[Sigma] = " <> ToString[NumberForm[sigma, {3, 1}]] <> " px)", RGBColor[1.0, 0.78, 0.35], 11, Bold, FontFamily -> "Helvetica"], {3 * halfW / 2, imgH - 16}]
        }
      ],
      RasterSize -> {imgW, imgH},
      ImageSize -> {imgW, imgH}
    ]
  ]
]];

(* 13. Relativistic Light-Pulse Wavefront & Caustic Folding *)
wfImpacts = Range[-11.0, 11.0, 0.5];
wfTrajs := wfTrajs = Table[
  TraceNullGeodesic[1.0, b, "StartX" -> 26.0, "MaxSteps" -> 1400, "StepSize" -> 0.22],
  {b, wfImpacts}
];
wfArcLengths := wfArcLengths = Map[
  Function[{pts}, Prepend[Accumulate[Norm /@ Differences[pts]], 0.0]],
  wfTrajs
];
wfInterp[pts_, arcs_, s_] := Module[{idx, s0, s1, frac},
  If[s <= 0.0, Return[First[pts]]];
  If[s >= Last[arcs], Return[Missing["Ended"]]];
  idx = First[FirstPosition[arcs, x_ /; x >= s, {Length[arcs]}]];
  If[idx <= 1, Return[First[pts]]];
  s0 = arcs[[idx - 1]]; s1 = arcs[[idx]];
  frac = If[s1 > s0, (s - s0) / (s1 - s0), 0.0];
  pts[[idx - 1]] + frac * (pts[[idx]] - pts[[idx - 1]])
];

renderSequence["wavefront_caustic", Function[{k, n},
  Module[{sNow, headPts, trails, validHeads, g},
    sNow = 56.0 * (k - 1) / n; (* advances smoothly from x = -26 across BH and past caustic *)
    trails = Table[
      Module[{pts = wfTrajs[[i]], arcs = wfArcLengths[[i]], captured, keep, pHead, col},
        captured = Abs[wfImpacts[[i]]] < 3.0 * Sqrt[3.0];
        col = If[captured, RGBColor[1.0, 0.45, 0.20], RGBColor[0.35, 0.88, 1.0]];
        pHead = wfInterp[pts, arcs, sNow];
        keep = Pick[pts, Thread[arcs <= sNow]];
        If[!MissingQ[pHead], keep = Append[keep, pHead]];
        If[Length[keep] >= 2,
          {Directive[col, Opacity[0.38], AbsoluteThickness[1.1]], Line[keep]},
          {}
        ]
      ],
      {i, Length[wfImpacts]}
    ];
    headPts = Table[
      Module[{p = wfInterp[wfTrajs[[i]], wfArcLengths[[i]], sNow], captured},
        captured = Abs[wfImpacts[[i]]] < 3.0 * Sqrt[3.0];
        If[!MissingQ[p], {p, captured}, Nothing]
      ],
      {i, Length[wfImpacts]}
    ];
    validHeads = First /@ headPts;
    g = Graphics[
      Join[
        trails,
        {
          {Directive[RGBColor[0.95, 0.78, 0.35], Dashed, Opacity[0.75], AbsoluteThickness[1.2]], Circle[{0, 0}, 3.0]},
          {Directive[Black, EdgeForm[Directive[RGBColor[1.0, 0.65, 0.3], AbsoluteThickness[1.5]]]], Disk[{0, 0}, 2.0]},
          Map[
            Function[{item},
              {
                If[item[[2]], RGBColor[1.0, 0.55, 0.25], RGBColor[0.75, 0.96, 1.0]],
                PointSize[0.011],
                Point[item[[1]]]
              }
            ],
            headPts
          ],
          Inset[Style["Relativistic Wavefront & Caustic Folding", White, 12, Bold, FontFamily -> "Helvetica"], {-20.5, 10.4}, {-1, 0}]
        }
      ],
      PlotRange -> {{-22.0, 22.0}, {-12.375, 12.375}},
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImagePadding -> 0,
      PlotRangePadding -> 0,
      AspectRatio -> imgH / imgW
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* 14. Rich Milky Way & Star-Cluster Panorama Orbiting Behind a Black Hole *)
milkyWayBase := milkyWayBase = BlockRandom[
  SeedRandom[42];
  Rasterize[
    Graphics[
      Join[
        {{RGBColor[0.015, 0.02, 0.05], Rectangle[{0, 0}, {360, 180}]}},
        (* Diagonal Milky Way nebula bands *)
        Table[
          With[{xc = x, yc = 90 + 28 * Sin[(x - 60) * Degree]},
            {
              {RGBColor[0.18, 0.28, 0.58, 0.16], Disk[{xc, yc}, 26]},
              {RGBColor[0.45, 0.30, 0.62, 0.12], Disk[{xc, yc + 6}, 16]},
              {RGBColor[0.95, 0.65, 0.35, 0.10], Disk[{xc, yc - 3}, 10]},
              {RGBColor[0.02, 0.02, 0.05, 0.25], Disk[{xc, yc + 1}, 6]}
            }
          ],
          {x, 0, 360, 8}
        ],
        (* Dense star field with realistic spectral colors (blue-white, white, gold, orange-red) *)
        Table[
          With[{
            sx = RandomReal[{0, 360}],
            sy = RandomReal[{5, 175}],
            sz = RandomReal[{0.35, 1.45}],
            c = RandomChoice[{
              RGBColor[0.72, 0.85, 1.0],
              RGBColor[0.95, 0.97, 1.0],
              RGBColor[1.0, 0.90, 0.68],
              RGBColor[1.0, 0.68, 0.45]
            }]
          },
            {c, Disk[{sx, sy}, sz]}
          ],
          {900}
        ],
        (* Bright star clusters along the galactic plane *)
        Table[
          With[{cx = Mod[x0 + RandomVariate[NormalDistribution[0, 4]], 360],
                cy = 90 + 28 * Sin[(x0 - 60) * Degree] + RandomVariate[NormalDistribution[0, 3.5]]},
            {RGBColor[0.85, 0.93, 1.0, 0.9], Disk[{cx, cy}, RandomReal[{0.6, 1.7}]]}
          ],
          {x0, {45, 135, 195, 280}}, {28}
        ]
      ],
      PlotRange -> {{0, 360}, {0, 180}},
      PlotRangePadding -> 0,
      ImagePadding -> 0,
      AspectRatio -> 1/2
    ],
    RasterSize -> {960, 480},
    ImageSize -> {960, 480}
  ]
];

renderSequence["milky_way_starfield_orbit", Function[{k, n},
  Module[{shiftPx, shiftedSky},
    shiftPx = Round[960 * (k - 1) / n];
    shiftedSky = Image[RotateLeft[#, shiftPx] & /@ ImageData[milkyWayBase]];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.85,
      "Inclination" -> 8.0,
      "CameraDistance" -> 16.5,
      "AccretionDisk" -> False,
      "BackgroundImage" -> shiftedSky
    ]
  ]
]];

(* 15. Orbiting Relativistic Hot Spot / Flare around a Spinning Kerr Black Hole *)
renderSequence["orbiting_hotspot_flare", Function[{k, n},
  Module[{a = 0.85, props, rSpot, omegaSpot, period, phase},
    props = BlackHoleProperties[1.0, a];
    rSpot = props["ProgradeISCO"] * 1.35;
    omegaSpot = 1.0 / (rSpot^(3/2) + a);
    period = 2.0 * Pi / omegaSpot;
    phase = period * (k - 1) / n; (* exact 1 full orbit -> seamless loop! *)
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> a,
      "Inclination" -> 20.0,
      "CameraDistance" -> 17.0,
      "DiskPhase" -> phase,
      "HotSpot" -> 2.2
    ]
  ]
]];

(* 16. Relativistic Zoom-Whirl Massive-Particle Orbit *)
zwOrbit := zwOrbit = TraceMassiveOrbit[1.0, 18.0, 0.0, 0.2335, "MaxSteps" -> 3600, "StepSize" -> 0.14];
renderSequence["zoom_whirl_orbit", Function[{k, n},
  Module[{nPts = Length[zwOrbit], idx, trailStart, trailPts, g},
    idx = Max[2, Round[nPts * k / n]];
    trailStart = Max[1, idx - 900];
    trailPts = zwOrbit[[trailStart ;; idx]];
    g = Graphics[
      {
        {Directive[RGBColor[0.95, 0.78, 0.35], Dashed, Opacity[0.65], AbsoluteThickness[1.1]], Circle[{0, 0}, 3.0]},
        {Directive[RGBColor[0.65, 0.72, 0.85], Dotted, Opacity[0.55], AbsoluteThickness[1.0]], Circle[{0, 0}, 6.0]},
        {Directive[RGBColor[0.35, 0.85, 1.0], Opacity[0.25], AbsoluteThickness[1.0]], Line[zwOrbit[[1 ;; idx]]]},
        {Directive[RGBColor[0.45, 0.94, 1.0], Opacity[0.95], AbsoluteThickness[2.2]], Line[trailPts]},
        {Directive[RGBColor[1.0, 0.92, 0.45], PointSize[0.022]], Point[zwOrbit[[idx]]]},
        {Directive[Black, EdgeForm[Directive[RGBColor[1.0, 0.65, 0.3], AbsoluteThickness[1.5]]]], Disk[{0, 0}, 2.0]},
        Inset[Style["Relativistic Zoom-Whirl Orbit (Timelike Geodesic)", White, 12, Bold, FontFamily -> "Helvetica"], {-20.5, 10.6}, {-1, 0}]
      },
      PlotRange -> {{-22.0, 22.0}, {-12.375, 12.375}},
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImagePadding -> 0,
      PlotRangePadding -> 0,
      AspectRatio -> imgH / imgW
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* 17. Tidal Disruption Event (Spaghettification of a Star Swarm) *)
tdeSwarm := tdeSwarm = BlockRandom[
  SeedRandom[7];
  Table[
    Module[{dr, dvr, dvp, pts},
      dr = RandomVariate[NormalDistribution[0, 0.55]];
      dvr = RandomVariate[NormalDistribution[0, 0.012]];
      dvp = RandomVariate[NormalDistribution[0, 0.010]];
      pts = TraceMassiveOrbit[1.0, 18.0 + dr, -0.18 + dvr, 0.245 + dvp, "MaxSteps" -> 1100, "StepSize" -> 0.18];
      {pts, RandomReal[{0.0, 1.0}]}
    ],
    {180}
  ]
];

renderSequence["tidal_disruption", Function[{k, n},
  Module[{stepIdx, dots, g},
    stepIdx = Max[1, Round[950 * (k - 1) / (n - 1)]];
    dots = Table[
      Module[{pts = tdeSwarm[[i, 1]], tint = tdeSwarm[[i, 2]], p, col},
        If[stepIdx <= Length[pts],
          p = pts[[stepIdx]];
          col = Blend[{RGBColor[1.0, 0.45, 0.15], RGBColor[1.0, 0.88, 0.45], RGBColor[0.75, 0.92, 1.0]}, tint];
          {col, PointSize[0.010], Point[p]},
          Nothing
        ]
      ],
      {i, Length[tdeSwarm]}
    ];
    g = Graphics[
      Join[
        {
          {Directive[RGBColor[0.95, 0.78, 0.35], Dashed, Opacity[0.60], AbsoluteThickness[1.1]], Circle[{0, 0}, 3.0]},
          {Directive[RGBColor[0.65, 0.72, 0.85], Dotted, Opacity[0.45], AbsoluteThickness[1.0]], Circle[{0, 0}, 6.0]}
        },
        dots,
        {
          {Directive[Black, EdgeForm[Directive[RGBColor[1.0, 0.65, 0.3], AbsoluteThickness[1.5]]]], Disk[{0, 0}, 2.0]},
          Inset[Style["Tidal Disruption Event (Spaghettification)", White, 12, Bold, FontFamily -> "Helvetica"], {-20.5, 10.6}, {-1, 0}]
        }
      ],
      PlotRange -> {{-22.0, 22.0}, {-12.375, 12.375}},
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImagePadding -> 0,
      PlotRangePadding -> 0,
      AspectRatio -> imgH / imgW
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* 18. Relativistic Polar Jets (Blandford-Znajek Funnel + Helical Plasma) *)
renderSequence["relativistic_jets", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, inc},
    inc = 22.0 + 16.0 * Cos[phase]; (* 38 deg -> 6 deg -> 38 deg *)
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.96,
      "Inclination" -> inc,
      "CameraDistance" -> 20.0,
      "Jets" -> 1.8,
      "DiskPhase" -> 2.0 * phase
    ]
  ]
]];

(* 19. Free-Falling Observer Plunge (Relativistic Aberration) *)
renderSequence["freefall_plunge", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, u, dist},
    u = 0.5 * (1.0 - Cos[phase]); (* 0 -> 1 -> 0 *)
    dist = 24.0 - 20.2 * u; (* plunges from 24M down to 3.8M and back *)
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.90,
      "Inclination" -> 12.0,
      "CameraDistance" -> dist,
      "ObserverFrame" -> "FreeFall",
      "FieldOfView" -> 62.0
    ]
  ]
]];

(* 20. 3D Kerr Lense-Thirring Nodal Precession & Ergosphere *)
kerr3DOrbit := kerr3DOrbit = TraceKerrOrbit[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, "MaxSteps" -> 2400, "StepSize" -> 0.28];
kerr3DErgo := kerr3DErgo = With[{m = 1.0, a = 0.95},
  ParametricPlot3D[
    With[{re = m + Sqrt[Max[0.0, m^2 - a^2 * Cos[th]^2]]},
      {Sqrt[re^2 + a^2] * Sin[th] * Cos[ph], Sqrt[re^2 + a^2] * Sin[th] * Sin[ph], re * Cos[th]}
    ],
    {th, 0.03, Pi - 0.03}, {ph, 0, 2 * Pi},
    Mesh -> None, PlotPoints -> 20,
    PlotStyle -> Directive[RGBColor[0.45, 0.72, 1.0], Opacity[0.24], Specularity[White, 20]]
  ]
];
renderSequence["kerr_3d_precession", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, idx, vp, g},
    idx = Max[2, Round[Length[kerr3DOrbit] * k / n]];
    vp = {2.6 * Cos[phase], 2.6 * Sin[phase], 1.15};
    g = Show[
      kerr3DErgo,
      Graphics3D[{
        {Directive[Black], Sphere[{0, 0, 0}, 1.312]},
        {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.5], AbsoluteThickness[1.2]], Line[{{0, 0, -5}, {0, 0, 5}}]},
        {Directive[RGBColor[0.35, 0.92, 1.0], AbsoluteThickness[1.7]], Line[kerr3DOrbit[[1 ;; idx]]]},
        {Directive[RGBColor[1.0, 0.90, 0.40]], Sphere[kerr3DOrbit[[idx]], 0.45]}
      }],
      PlotRange -> {{-14, 14}, {-14, 14}, {-10, 10}},
      Boxed -> False, Axes -> False,
      Background -> RGBColor[0.03, 0.04, 0.08],
      ViewPoint -> vp,
      Lighting -> "Neutral"
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* 21. Exact Bardeen Analytical Kerr Shadow Curve Morph *)
renderSequence["kerr_shadow_morph", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, aStar, c0, c30, c60, schw, g},
    aStar = 0.998 * (0.5 * (1.0 - Cos[phase]));
    schw = BlackHoleShadowCurve[1.0, 0.0, 0.0, "Samples" -> 120];
    c0 = BlackHoleShadowCurve[1.0, aStar, 0.0, "Samples" -> 140];
    c30 = BlackHoleShadowCurve[1.0, aStar, 30.0, "Samples" -> 140];
    c60 = BlackHoleShadowCurve[1.0, aStar, 60.0, "Samples" -> 140];
    g = Graphics[
      {
        {Directive[GrayLevel[0.5, 0.45], Dashed, AbsoluteThickness[1.1]], Line[schw]},
        {Directive[RGBColor[0.45, 0.85, 1.0], Opacity[0.6], AbsoluteThickness[1.6]], Line[c60]},
        {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.8], AbsoluteThickness[1.9]], Line[c30]},
        {Directive[RGBColor[1.0, 0.45, 0.22], AbsoluteThickness[2.5]], Line[c0]},
        Inset[Style["Analytical Kerr Shadow Boundary   a* = " <> ToString[NumberForm[aStar, {4, 3}]], White, 12, Bold, FontFamily -> "Helvetica"], {-10.5, 5.8}, {-1, 0}],
        Inset[Style["0\[Degree] (edge-on)   30\[Degree]   60\[Degree]   --- Schwarzschild", RGBColor[0.85, 0.88, 0.95], 10, FontFamily -> "Helvetica"], {-10.5, -5.8}, {-1, 0}]
      },
      PlotRange -> {{-11.5, 11.5}, {-6.47, 6.47}},
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImagePadding -> 0, PlotRangePadding -> 0,
      AspectRatio -> imgH / imgW
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* 22. Binary Black Hole Inspiral & Eyebrow Shadows (Majumdar-Papapetrou) *)
renderSequence["binary_black_hole_orbit", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n},
    BinaryBlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Mass1" -> 1.0,
      "Mass2" -> 1.0,
      "Separation" -> 4.6,
      "OrbitalPhase" -> phase,
      "CameraDistance" -> 19.0,
      "Inclination" -> 14.0,
      "AccretionDisk" -> True
    ]
  ]
]];

(* 23. Volumetric Thick Torus + Diagnostic Redshift & Winding-Number Split *)
renderSequence["thick_torus_and_diagnostics", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, spin, w3 = imgW / 3, imgTorus, imgRed, imgWind, comp},
    spin = 0.95 * Sin[phase];
    imgTorus = BlackHoleRender[ImageSize -> {w3, imgH}, "Spin" -> spin, "Metric" -> "Kerr", "Inclination" -> 16.0, "DiskThickness" -> 0.28, "CameraDistance" -> 18.0];
    imgRed = BlackHoleRender[ImageSize -> {w3, imgH}, "Spin" -> spin, "Metric" -> "Kerr", "Inclination" -> 16.0, "RenderMode" -> "Redshift", "CameraDistance" -> 18.0];
    imgWind = BlackHoleRender[ImageSize -> {w3, imgH}, "Spin" -> spin, "Metric" -> "Kerr", "Inclination" -> 16.0, "RenderMode" -> "WindingNumber", "CameraDistance" -> 18.0];
    comp = ImageAssemble[{{imgTorus, imgRed, imgWind}}];
    Rasterize[
      Show[
        comp,
        Epilog -> {
          {Directive[GrayLevel[0.7, 0.45], AbsoluteThickness[1.0]], Line[{{w3, 0}, {w3, imgH}}], Line[{{2 * w3, 0}, {2 * w3, imgH}}]},
          Inset[Style["Thick Torus", White, 10, Bold, FontFamily -> "Helvetica"], {w3 / 2, imgH - 14}],
          Inset[Style["Redshift g", RGBColor[0.45, 0.88, 1.0], 10, Bold, FontFamily -> "Helvetica"], {3 * w3 / 2, imgH - 14}],
          Inset[Style["Winding Number", RGBColor[1.0, 0.72, 0.35], 10, Bold, FontFamily -> "Helvetica"], {5 * w3 / 2, imgH - 14}]
        }
      ],
      RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}
    ]
  ]
]];

(* 24. Traversable Ellis Wormhole Flythrough (Universe A l = +9 -> Throat l = 0 -> Universe B l = -9) *)
renderSequence["wormhole_flythrough", Function[{k, n},
  Module[{u = (k - 1) / Max[1, n - 1], camL, yaw},
    (* Seamless ping-pong or full transit: fly +8.5 -> 0 -> -8.5 during first 65%, pause/sweep in Universe B, or smooth cosine loop +8.5 <-> -8.5 *)
    camL = 8.5 * Cos[2.0 * Pi * (k - 1) / n];
    yaw = 14.0 * Sin[2.0 * Pi * (k - 1) / n];
    WormholeRender[
      ImageSize -> {imgW, imgH},
      "ThroatRadius" -> 1.6,
      "CameraPosition" -> camL,
      "Yaw" -> yaw,
      "Pitch" -> 4.0 * Sin[2.0 * Pi * (k - 1) / n],
      "FieldOfView" -> 62.0
    ]
  ]
]];

(* 25. Kerr-Newman Electric Charge Sweep (Q = 0 -> 0.96 -> 0, Horizon & Shadow Contraction) *)
renderSequence["kerr_newman_charge_sweep", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, q, img, curve, props},
    q = 0.96 * (0.5 * (1.0 - Cos[phase]));
    props = BlackHoleProperties[1.0, 0.25, q];
    img = BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.25,
      "Charge" -> q,
      "Inclination" -> 12.0,
      "CameraDistance" -> 16.5,
      "Jets" -> 0.6
    ];
    Rasterize[
      Show[
        img,
        Epilog -> {
          Inset[
            Style[
              "Kerr-Newman  q* = " <> ToString[NumberForm[q, {3, 2}]] <>
              "   r+ = " <> ToString[NumberForm[props["OuterHorizon"], {3, 2}]] <>
              "M   b_c = " <> ToString[NumberForm[props["CriticalImpactParameter"], {3, 2}]] <> "M",
              White, 11, Bold, FontFamily -> "Helvetica"
            ],
            {imgW / 2, imgH - 16}
          ]
        }
      ],
      RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}
    ]
  ]
]];

(* 26. 360-Degree Equirectangular VR Panorama Orbiting a Spinning Kerr Black Hole *)
renderSequence["black_hole_360_panorama", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, inc},
    inc = 16.0 * Sin[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.92,
      "Inclination" -> inc,
      "CameraDistance" -> 11.5,
      "Projection" -> "Equirectangular",
      "Jets" -> 1.3,
      "DiskPhase" -> 16.0 * (k - 1) / n
    ]
  ]
]];

(* 27. Stereoscopic 3D Red-Cyan Anaglyph Kerr Black Hole *)
renderSequence["black_hole_stereo_anaglyph", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, inc},
    inc = 18.0 + 10.0 * Sin[phase];
    BlackHoleRender[
      ImageSize -> {imgW, imgH},
      "Spin" -> 0.94,
      "Inclination" -> inc,
      "CameraDistance" -> 15.0,
      "Stereo" -> "Anaglyph",
      "StereoBaseline" -> 0.65,
      "DiskThickness" -> 0.16,
      "DiskPhase" -> 14.0 * (k - 1) / n
    ]
  ]
]];

(* 28. EHT Walker-Penrose Polarization Swirl Map (Spin & Inclination Sweep) *)
renderSequence["eht_polarization_swirl", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, aStar, inc, pol},
    aStar = 0.96 * (0.5 * (1.0 - Cos[phase]));
    inc = 72.0 - 18.0 * (0.5 * (1.0 - Cos[phase]));
    pol = BlackHolePolarizationPlot[
      ImageSize -> {imgW, imgH},
      "Resolution" -> {288, 162},
      "Spin" -> aStar,
      "Inclination" -> inc,
      "CameraDistance" -> 27.0,
      "FieldOfView" -> 60.0,
      "DiskOuterRadius" -> 14.0,
      "MagneticField" -> "Helical",
      "TickGrid" -> 16,
      "BlurRadius" -> 1.6
    ];
    Rasterize[
      Show[
        pol,
        Epilog -> {
          Inset[
            Style[
              "EHT Walker-Penrose EVPA Swirl   a* = " <> ToString[NumberForm[aStar, {3, 2}]] <>
              "   i = " <> ToString[Round[90 - inc]] <> "\[Degree] from spin axis",
              White, 11, Bold, FontFamily -> "Helvetica"
            ],
            {144, 154}
          ]
        }
      ],
      RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}
    ]
  ]
]];

(* 29. Relativistic Fe K-alpha X-Ray Line Profile + Redshift Map Split *)
renderSequence["xray_iron_line_profile", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, aStar, halfW = imgW / 2, imgRed, spec0, specK, specGfx},
    aStar = 0.98 * (0.5 * (1.0 - Cos[phase]));
    imgRed = BlackHoleRender[
      ImageSize -> {halfW, imgH},
      "Spin" -> aStar,
      "Metric" -> "Kerr",
      "Inclination" -> 35.0,
      "CameraDistance" -> 36.0,
      "DiskOuterRadius" -> 16.0,
      "RenderMode" -> "Redshift"
    ];
    spec0 = BlackHoleSpectrum[0.0, 35.0, "Bins" -> 76, "Resolution" -> 180, "DiskOuterRadius" -> 18.0];
    specK = BlackHoleSpectrum[aStar, 35.0, "Bins" -> 76, "Resolution" -> 180, "DiskOuterRadius" -> 18.0];
    specGfx = ListLinePlot[
      {spec0, specK},
      PlotRange -> {{1.5, 8.2}, {0, 1.12}},
      PlotStyle -> {
        Directive[RGBColor[0.40, 0.88, 1.0], Dashed, AbsoluteThickness[1.4]],
        Directive[RGBColor[1.0, 0.65, 0.25], AbsoluteThickness[2.2]]
      },
      Epilog -> {
        {Directive[GrayLevel[0.65, 0.5], Dotted], Line[{{6.4, 0}, {6.4, 1.08}}]},
        Inset[Style["a* = " <> ToString[NumberForm[aStar, {3, 2}]], RGBColor[1.0, 0.72, 0.32], 11, Bold, FontFamily -> "Helvetica"], {2.7, 0.96}],
        Inset[Style["--- a* = 0.00", RGBColor[0.40, 0.88, 1.0], 10, FontFamily -> "Helvetica"], {2.7, 0.84}]
      },
      Frame -> True,
      FrameStyle -> Directive[GrayLevel[0.7], 9],
      FrameLabel -> {"Observed Energy (keV)", "Flux"},
      PlotLabel -> Style["Fe K\[Alpha] Line (6.4 keV)", White, 11, Bold, FontFamily -> "Helvetica"],
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImageSize -> {halfW, imgH},
      AspectRatio -> imgH / halfW
    ];
    ImageAssemble[{{imgRed, Rasterize[specGfx, RasterSize -> {halfW, imgH}, ImageSize -> {halfW, imgH}]}}]
  ]
]];

(* 30. 3D Kerr Tidal Disruption ("Spaghettification") Around Ergosphere *)
tidalSeq := tidalSeq = TraceTidalDisruption[
  1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30,
  "StarRadius" -> 0.95, "Particles" -> 220, "Snapshots" -> nFrames, "StepsPerSnapshot" -> 18, "StepSize" -> 0.30
];
renderSequence["kerr_3d_tidal_disruption", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, pts, vp, rPlus = 1.312, g},
    pts = tidalSeq[[k]];
    vp = {2.1 * Cos[0.45 * phase - 0.8], 2.1 * Sin[0.45 * phase - 0.8], 0.95};
    g = Show[
      kerr3DErgo,
      Graphics3D[{
        {Directive[Black], Sphere[{0, 0, 0}, rPlus]},
        {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.4], AbsoluteThickness[1.1]], Line[{{0, 0, -4.5}, {0, 0, 4.5}}]},
        {Directive[RGBColor[1.0, 0.72, 0.26], PointSize[0.017]], Point[pts]}
      }],
      PlotRange -> {{-14, 14}, {-14, 14}, {-8, 8}},
      Boxed -> False, Axes -> False,
      Background -> RGBColor[0.03, 0.04, 0.08],
      ViewPoint -> vp,
      Lighting -> "Neutral"
    ];
    Rasterize[g, RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}]
  ]
]];

(* 31. GW150914 Gravitational-Wave Chirp + Binary Coalescence (with Audio!) *)
gw150914WF := gw150914WF = BinaryBlackHoleWaveform[36.0, 29.0, "Duration" -> 3.0, "SampleRate" -> 4096];
gw150914Aud := gw150914Aud = BinaryBlackHoleAudio[36.0, 29.0, "Duration" -> 3.0, "SampleRate" -> 4096];
renderSequence["gw150914_chirp_merger", Function[{k, n},
  Module[{dir, tNow, prog, sep, orbPhase, halfW = imgW / 2, leftImg, tPts, hpPts, traceIdx, rightGfx},
    If[k == 1,
      dir = FileNameJoin[{framesRoot, "gw150914_chirp_merger"}];
      Export[FileNameJoin[{dir, "chirp.wav"}], gw150914Aud]
    ];
    tNow = 3.0 * (k - 1) / Max[1, n - 1];
    prog = Clip[tNow / 2.52, {0.0, 1.0}];
    sep = 1.65 + 5.2 * (1.0 - prog)^1.25;
    orbPhase = 14.0 * prog^1.65 + 4.0 * Max[0.0, tNow - 2.52];
    leftImg = BinaryBlackHoleRender[
      ImageSize -> {halfW, imgH},
      "Mass1" -> 1.1, "Mass2" -> 0.9,
      "Separation" -> sep,
      "OrbitalPhase" -> orbPhase,
      "Inclination" -> 18.0,
      "CameraDistance" -> 19.0,
      "AccretionDisk" -> True
    ];
    traceIdx = Range[1, Length[gw150914WF["Time"]], 12];
    tPts = gw150914WF["Time"][[traceIdx]];
    hpPts = Transpose[{tPts, gw150914WF["HPlus"][[traceIdx]] * 10^21}];
    rightGfx = ListLinePlot[
      hpPts,
      PlotRange -> {{0, 3.0}, {-1.35, 1.35}},
      PlotStyle -> Directive[RGBColor[0.40, 0.88, 1.0], AbsoluteThickness[1.3]],
      Epilog -> {
        {Directive[RGBColor[1.0, 0.55, 0.25], AbsoluteThickness[1.8]], Line[{{tNow, -1.3}, {tNow, 1.3}}]},
        Inset[Style["GW150914  (36+29 Msun)", White, 11, Bold, FontFamily -> "Helvetica"], {1.3, 1.12}],
        Inset[Style["t = " <> ToString[NumberForm[tNow, {3, 2}]] <> " s", RGBColor[1.0, 0.72, 0.35], 10, FontFamily -> "Helvetica"], {1.3, -1.12}]
      },
      Frame -> True,
      FrameStyle -> Directive[GrayLevel[0.7], 9],
      FrameLabel -> {"Time (s)", "Strain (10^-21)"},
      Background -> RGBColor[0.03, 0.04, 0.08],
      ImageSize -> {halfW, imgH},
      AspectRatio -> imgH / halfW
    ];
    ImageAssemble[{{leftImg, Rasterize[rightGfx, RasterSize -> {halfW, imgH}, ImageSize -> {halfW, imgH}]}}]
  ]
]];

(* 32. 3D Flamm's Paraboloid Spatial Curvature Funnel (Electric Charge Sweep) *)
renderSequence["flamm_paraboloid_embedding", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, q, vp, g},
    q = 0.94 * (0.5 * (1.0 - Cos[phase]));
    vp = {2.15 * Cos[phase], 2.15 * Sin[phase], 0.95};
    g = BlackHoleEmbeddingPlot3D[
      "Type" -> "Flamm",
      "Mass" -> 1.0,
      "Charge" -> q,
      "MaxRadius" -> 10.5,
      ImageSize -> {imgW, imgH},
      ViewPoint -> vp
    ];
    Rasterize[
      Show[
        g,
        Epilog -> {
          Inset[Style["Flamm's Paraboloid   q* = " <> ToString[NumberForm[q, {3, 2}]], White, 12, Bold, FontFamily -> "Helvetica"], {imgW / 2, imgH - 18}]
        }
      ],
      RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}
    ]
  ]
]];

(* 33. Smarr Isometric 3D Kerr Horizon Embedding (Negative Polar Curvature Transition) *)
renderSequence["kerr_horizon_smarr_embedding", Function[{k, n},
  Module[{phase = 2.0 * Pi * (k - 1) / n, aStar, vp, g, tagCol},
    aStar = 0.99 * (0.5 * (1.0 - Cos[phase]));
    vp = {2.25 * Cos[phase], 2.25 * Sin[phase], 0.85};
    tagCol = If[aStar > Sqrt[3.0] / 2.0, RGBColor[1.0, 0.42, 0.48], RGBColor[0.45, 0.88, 1.0]];
    g = BlackHoleEmbeddingPlot3D[
      "Type" -> "KerrHorizon",
      "Mass" -> 1.0,
      "Spin" -> aStar,
      ImageSize -> {imgW, imgH},
      ViewPoint -> vp
    ];
    Rasterize[
      Show[
        g,
        Epilog -> {
          Inset[
            Style[
              "Smarr Kerr Horizon   a* = " <> ToString[NumberForm[aStar, {3, 2}]] <>
              If[aStar > Sqrt[3.0] / 2.0, "  (Negative Polar Curvature)", ""],
              tagCol, 12, Bold, FontFamily -> "Helvetica"
            ],
            {imgW / 2, imgH - 18}
          ]
        }
      ],
      RasterSize -> {imgW, imgH}, ImageSize -> {imgW, imgH}
    ]
  ]
]];

Print["All requested frame sequences rendered successfully."];
