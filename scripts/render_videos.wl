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

Print["All requested frame sequences rendered successfully."];
