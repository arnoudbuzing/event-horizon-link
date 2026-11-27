(* ::Package:: *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

outDir = FileNameJoin[{Directory[], "images"}];
If[!DirectoryQ[outDir], CreateDirectory[outDir]];

(* Build a rich equirectangular celestial skybox with a latitude/longitude grid
   and a glowing golden-cyan background galaxy right behind the black hole (u=0.5, v=0.5). *)
skybox = Rasterize[
  Graphics[
    {
      (* Deep space backdrop *)
      {RGBColor[0.04, 0.06, 0.14], Rectangle[{0, 0}, {360, 180}]},
      (* Subtle galactic band *)
      Table[
        {RGBColor[0.14, 0.22, 0.42, 0.18], Disk[{x, 90 + 24 * Sin[x * Degree]}, 18]},
        {x, 0, 360, 10}
      ],
      (* Celestial latitude/longitude grid *)
      {Directive[RGBColor[0.35, 0.65, 0.95], Opacity[0.55], AbsoluteThickness[1.0]],
        Table[Line[{{x, 0}, {x, 180}}], {x, 0, 360, 15}],
        Table[Line[{{0, y}, {360, y}}], {y, 15, 165, 15}]
      },
      (* Bright equatorial & meridian reference lines *)
      {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.75], AbsoluteThickness[1.6]],
        Line[{{0, 90}, {360, 90}}],
        Line[{{180, 0}, {180, 180}}]
      },
      (* Bright background galaxy directly behind the black hole to form an Einstein ring *)
      {RGBColor[1.0, 0.55, 0.25, 0.35], Disk[{180, 90}, 14]},
      {RGBColor[1.0, 0.85, 0.55, 0.75], Disk[{180, 90}, 6.5]},
      {RGBColor[1.0, 0.98, 0.90, 1.0], Disk[{180, 90}, 2.8]},
      (* Offset companion nebula *)
      {RGBColor[0.35, 0.85, 1.0, 0.55], Disk[{196, 98}, 5.5]},
      {RGBColor[0.85, 0.97, 1.0, 0.9], Disk[{196, 98}, 2.0]}
    },
    PlotRange -> {{0, 360}, {0, 180}},
    PlotRangePadding -> 0,
    ImagePadding -> 0,
    AspectRatio -> 1/2
  ],
  RasterSize -> {1024, 512},
  ImageSize -> {1024, 512}
];
Export[FileNameJoin[{outDir, "skybox_equirectangular.png"}], skybox];

t1 = AbsoluteTiming[
  einsteinImg = BlackHoleRender[
    ImageSize -> {720, 405},
    "Spin" -> 0.0,
    "Inclination" -> 0.0,
    "CameraDistance" -> 18.0,
    "AccretionDisk" -> False,
    "BackgroundImage" -> skybox
  ]
];
Print["Schwarzschild Einstein-ring skybox (720x405) completed in ", First[t1], " s"];
Export[FileNameJoin[{outDir, "lensing_skybox_einstein_ring.png"}], einsteinImg];

t2 = AbsoluteTiming[
  kerrSkyImg = BlackHoleRender[
    ImageSize -> {720, 405},
    "Spin" -> 0.98,
    "Inclination" -> 12.0,
    "CameraDistance" -> 16.0,
    "AccretionDisk" -> True,
    "BackgroundImage" -> skybox
  ]
];
Print["Kerr (a*=0.98) + skybox + disk (720x405) completed in ", First[t2], " s"];
Export[FileNameJoin[{outDir, "kerr_skybox_disk.png"}], kerrSkyImg];

Print["Saved skybox lensing previews to ", outDir];
