VerificationTest[
  EventHorizonLibraryVersion[],
  100,
  TestID -> "library-version-loads"
]

VerificationTest[
  Module[{props = BlackHoleProperties[1.0]},
    AssociationQ[props] &&
    Abs[props["OuterHorizon"] - 2.0] < 10^-12 &&
    Abs[props["ProgradePhotonOrbit"] - 3.0] < 10^-12 &&
    Abs[props["ProgradeISCO"] - 6.0] < 10^-12 &&
    Abs[props["CriticalImpactParameter"] - 3.0 * Sqrt[3.0]] < 10^-12
  ],
  True,
  TestID -> "schwarzschild-properties-exact"
]

VerificationTest[
  Module[{props = BlackHoleProperties[2.0, 1.0]},
    Abs[props["OuterHorizon"] - 2.0] < 10^-10 &&
    Abs[props["ProgradeISCO"] - 2.0] < 10^-5 &&
    Abs[props["RetrogradeISCO"] - 18.0] < 10^-5
  ],
  True,
  TestID -> "extremal-kerr-properties"
]

VerificationTest[
  Module[{pts = TraceNullGeodesic[1.0, 4.0], lastR},
    lastR = Norm[Last[pts]];
    MatrixQ[pts, NumericQ] && Dimensions[pts][[2]] == 2 && lastR < 2.2
  ],
  True,
  TestID -> "geodesic-captured-below-critical-b"
]

VerificationTest[
  Module[{pts = TraceNullGeodesic[1.0, 8.0], lastR},
    lastR = Norm[Last[pts]];
    MatrixQ[pts, NumericQ] && lastR > 25.0 && Last[pts][[2]] < 8.0
  ],
  True,
  TestID -> "geodesic-deflected-above-critical-b"
]

VerificationTest[
  Module[{img = BlackHoleRender[ImageSize -> {160, 90}]},
    ImageQ[img] && ImageDimensions[img] === {160, 90} && ImageChannels[img] === 3
  ],
  True,
  TestID -> "black-hole-render-image-dimensions"
]

VerificationTest[
  Head[BlackHoleGeodesicPlot[1.0]],
  Graphics,
  TestID -> "geodesic-plot-returns-graphics"
]

VerificationTest[
  Module[{img = BlackHoleRender[ImageSize -> {160, 90}, "Spin" -> 0.95]},
    ImageQ[img] && ImageDimensions[img] === {160, 90} && ImageChannels[img] === 3
  ],
  True,
  TestID -> "kerr-render-prograde-spin"
]

VerificationTest[
  Module[{img = BlackHoleRender[ImageSize -> {160, 90}, "Spin" -> -0.9, "Inclination" -> 10.0]},
    ImageQ[img] && ImageDimensions[img] === {160, 90} && ImageChannels[img] === 3
  ],
  True,
  TestID -> "kerr-render-retrograde-spin"
]

VerificationTest[
  Module[{img0, imgKerr},
    img0 = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.0, "Metric" -> "Kerr"];
    imgKerr = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.98];
    ImageQ[img0] && ImageQ[imgKerr] &&
      Mean[Flatten[Abs[ImageData[img0] - ImageData[imgKerr]]]] > 0.02
  ],
  True,
  TestID -> "kerr-high-spin-differs-from-schwarzschild"
]

VerificationTest[
  Module[{bg, img, data, corner, center},
    bg = ConstantImage[RGBColor[0.15, 0.45, 0.95], {64, 32}];
    img = BlackHoleRender[
      ImageSize -> {120, 68},
      "BackgroundImage" -> bg,
      "AccretionDisk" -> False,
      "Inclination" -> 0.0
    ];
    data = ImageData[img];
    corner = data[[2, 2]];
    center = data[[34, 60]];
    ImageQ[img] && corner[[3]] > corner[[1]] + 0.2 && Norm[center] < 0.01
  ],
  True,
  TestID -> "schwarzschild-background-image-and-no-disk"
]

VerificationTest[
  Module[{bg, img, data, corner},
    bg = ConstantImage[RGBColor[0.9, 0.3, 0.2], {64, 32}];
    img = BlackHoleRender[
      ImageSize -> {120, 68},
      "Spin" -> 0.95,
      "BackgroundImage" -> bg,
      "AccretionDisk" -> False
    ];
    data = ImageData[img];
    corner = data[[2, 2]];
    ImageQ[img] && corner[[1]] > corner[[3]] + 0.2
  ],
  True,
  TestID -> "kerr-background-image-lensing"
]

VerificationTest[
  Module[{pts = TraceMassiveOrbit[1.0, 10.0, 0.0, Sqrt[1.0 / 7.0], "MaxSteps" -> 400, "StepSize" -> 0.2], radii},
    radii = Norm /@ pts;
    MatrixQ[pts, NumericQ] && Max[Abs[radii - 10.0]] < 0.01
  ],
  True,
  TestID -> "massive-circular-orbit-exact"
]

VerificationTest[
  Head[BlackHoleOrbitPlot[1.0, 14.0, 0.0, 0.295, "MaxSteps" -> 1200]],
  Graphics,
  TestID -> "black-hole-orbit-plot-returns-graphics"
]

VerificationTest[
  Module[{imgA, imgB},
    imgA = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.9, "DiskPhase" -> 0.0, "HotSpot" -> 1.5];
    imgB = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.9, "DiskPhase" -> 15.0, "HotSpot" -> 1.5];
    ImageQ[imgA] && ImageQ[imgB] && Mean[Flatten[Abs[ImageData[imgA] - ImageData[imgB]]]] > 0.005
  ],
  True,
  TestID -> "kerr-hotspot-diskphase-animates"
]
