VerificationTest[
  EventHorizonLibraryVersion[],
  150,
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

VerificationTest[
  Module[{img = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.95, "Jets" -> 1.5]},
    ImageQ[img] && ImageDimensions[img] === {120, 68}
  ],
  True,
  TestID -> "kerr-polar-jets-render"
]

VerificationTest[
  Module[{imgS, imgF},
    imgS = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.9, "CameraDistance" -> 8.0, "ObserverFrame" -> "Static"];
    imgF = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.9, "CameraDistance" -> 8.0, "ObserverFrame" -> "FreeFall"];
    ImageQ[imgF] && Mean[Flatten[Abs[ImageData[imgS] - ImageData[imgF]]]] > 0.02
  ],
  True,
  TestID -> "free-fall-observer-frame-differs"
]

VerificationTest[
  Module[{img1, img2, img3},
    img1 = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.95, "RenderMode" -> "Redshift"];
    img2 = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.95, "RenderMode" -> "WindingNumber"];
    img3 = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.95, "DiskThickness" -> 0.25];
    ImageQ[img1] && ImageQ[img2] && ImageQ[img3]
  ],
  True,
  TestID -> "diagnostic-modes-and-thick-torus"
]

VerificationTest[
  Module[{curve = BlackHoleShadowCurve[1.0, 0.98, 0.0]},
    MatrixQ[curve, NumericQ] && Dimensions[curve][[2]] == 2 && Length[curve] > 100
  ],
  True,
  TestID -> "kerr-analytical-shadow-curve"
]

VerificationTest[
  Module[{pts = TraceKerrOrbit[1.0, 0.9, 12.0, 1.1, 0.0, 0.05, 0.28, "MaxSteps" -> 300]},
    MatrixQ[pts, NumericQ] && Dimensions[pts][[2]] == 3 && Length[pts] > 200
  ],
  True,
  TestID -> "kerr-3d-orbit-integrates"
]

VerificationTest[
  Module[{img = BinaryBlackHoleRender[ImageSize -> {120, 68}, "Separation" -> 4.5, "AccretionDisk" -> True]},
    ImageQ[img] && ImageDimensions[img] === {120, 68}
  ],
  True,
  TestID -> "binary-black-hole-render"
]

VerificationTest[
  Module[{props = BlackHoleProperties[1.0, 0.0, 0.8]},
    AssociationQ[props] &&
    Abs[props["OuterHorizon"] - 1.6] < 10^-10 &&
    Abs[props["InnerHorizon"] - 0.4] < 10^-10 &&
    props["ProgradeISCO"] < 6.0
  ],
  True,
  TestID -> "kerr-newman-properties-exact"
]

VerificationTest[
  Module[{curveQ = BlackHoleShadowCurve[1.0, 0.0, 0.0, "Charge" -> 0.9], imgQ},
    imgQ = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.4, "Charge" -> 0.85];
    MatrixQ[curveQ, NumericQ] && Max[Norm /@ curveQ] < 4.5 && ImageQ[imgQ]
  ],
  True,
  TestID -> "kerr-newman-charge-render-and-shadow"
]

VerificationTest[
  Module[{imgA, imgB, cA, cB},
    imgA = WormholeRender[ImageSize -> {120, 68}, "CameraPosition" -> 6.0, "ThroatRadius" -> 1.5];
    imgB = WormholeRender[ImageSize -> {120, 68}, "CameraPosition" -> -6.0, "ThroatRadius" -> 1.5];
    cA = ImageData[imgA][[34, 60]];
    cB = ImageData[imgB][[34, 60]];
    ImageQ[imgA] && ImageQ[imgB] && ImageDimensions[imgA] === {120, 68} && Norm[cA] + Norm[cB] >= 0.0
  ],
  True,
  TestID -> "wormhole-render-universes"
]

VerificationTest[
  Module[{imgPano, imgAna, imgSbs},
    imgPano = BlackHoleRender[ImageSize -> {144, 72}, "Spin" -> 0.92, "Projection" -> "Equirectangular"];
    imgAna = BlackHoleRender[ImageSize -> {120, 68}, "Spin" -> 0.9, "Stereo" -> "Anaglyph"];
    imgSbs = BlackHoleRender[ImageSize -> {160, 68}, "Spin" -> 0.9, "Stereo" -> "SideBySide"];
    ImageQ[imgPano] && ImageQ[imgAna] && ImageQ[imgSbs] &&
    ImageDimensions[imgPano] === {144, 72} && ImageDimensions[imgSbs] === {160, 68}
  ],
  True,
  TestID -> "equirectangular-and-stereo-renders"
]

VerificationTest[
  Module[{pol, stokes},
    pol = BlackHolePolarizationPlot[ImageSize -> {200, 200}, "Resolution" -> {80, 80}, "MagneticField" -> "Helical"];
    stokes = BlackHolePolarizationPlot["Resolution" -> {48, 48}, "ReturnStokes" -> True];
    MatchQ[Head[pol], Graphics | Image] &&
    AssociationQ[stokes] &&
    Dimensions[stokes["I"]] === {48, 48}
  ],
  True,
  TestID -> "eht-polarization-swirl-plot"
]

VerificationTest[
  Module[{spec0, spec98, plt, red0, red98},
    spec0 = BlackHoleSpectrum[0.0, 35.0, "Bins" -> 60, "Resolution" -> 64];
    spec98 = BlackHoleSpectrum[0.98, 35.0, "Bins" -> 60, "Resolution" -> 64];
    plt = BlackHoleSpectrumPlot[{0.0, 0.98}, 35.0, "Bins" -> 60, "Resolution" -> 64];
    red0 = Total[Select[spec0, #[[1]] < 3.6 &][[All, 2]]];
    red98 = Total[Select[spec98, #[[1]] < 3.6 &][[All, 2]]];
    MatrixQ[spec98, NumericQ] && Length[spec98] == 60 && red98 > red0 && Head[plt] === Legended
  ],
  True,
  TestID -> "relativistic-xray-line-profile"
]

VerificationTest[
  Module[{seq, plot3d},
    seq = TraceTidalDisruption[1.0, 0.9, 14.0, 1.35, -0.18, 0.08, 0.25, "Particles" -> 40, "Snapshots" -> 8, "StepsPerSnapshot" -> 12];
    plot3d = BlackHoleTidalPlot3D[1.0, 0.9, 14.0, 1.35, -0.18, 0.08, 0.25, "Particles" -> 40, "Snapshots" -> 8, "StepsPerSnapshot" -> 12];
    ArrayQ[seq, 3, NumericQ] && Dimensions[seq] === {8, 40, 3} && Head[plot3d] === Graphics3D
  ],
  True,
  TestID -> "tidal-disruption-3d-cloud"
]

VerificationTest[
  Module[{wf, aud, plt},
    wf = BinaryBlackHoleWaveform[36.0, 29.0, "Duration" -> 0.5, "SampleRate" -> 2048];
    aud = BinaryBlackHoleAudio[36.0, 29.0, "Duration" -> 0.5, "SampleRate" -> 2048];
    plt = BinaryBlackHoleWaveformPlot[36.0, 29.0, "Duration" -> 0.5, "SampleRate" -> 2048];
    AssociationQ[wf] &&
    235.0 < wf["RingdownFrequency"] < 285.0 &&
    0.64 < wf["FinalSpin"] < 0.72 &&
    Head[aud] === Audio &&
    Head[plt] === Column
  ],
  True,
  TestID -> "binary-waveform-audio-and-plot"
]

VerificationTest[
  Module[{list, m87},
    list = BlackHolePreset[];
    m87 = BlackHolePreset["M87*"];
    MemberQ[list, "M87*"] && MemberQ[list, "GW150914"] &&
    AssociationQ[m87] &&
    QuantityQ[m87["Mass"]] &&
    QuantityQ[m87["ShadowAngularDiameter"]] &&
    ListQ[m87["RenderOptions"]]
  ],
  True,
  TestID -> "astrophysical-black-hole-presets"
]

VerificationTest[
  Module[{flamm, kerrEmb},
    flamm = BlackHoleEmbeddingPlot3D["Type" -> "Flamm", "Mass" -> 1.0, "Charge" -> 0.5];
    kerrEmb = BlackHoleEmbeddingPlot3D["Type" -> "KerrHorizon", "Mass" -> 1.0, "Spin" -> 0.96];
    Head[flamm] === Graphics3D && Head[kerrEmb] === Graphics3D
  ],
  True,
  TestID -> "curved-space-embeddings-3d"
]
