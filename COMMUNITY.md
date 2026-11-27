# Exploring Black Holes and Gravitational Lensing in the Wolfram Language with EventHorizonLink

**[EventHorizonLink](https://resources.wolframcloud.com/PacletRepository/resources/ArnoudBuzing/EventHorizonLink/)** is a new paclet on the Wolfram Language Paclet Repository for simulating and visualizing Schwarzschild and rotating Kerr black holes directly in the Wolfram Language.

The goal of the paclet is to make general-relativistic optics and black hole geometry interactive and easy to explore—whether you are studying black hole physics in an undergraduate course, testing how light bends near a photon sphere, or rendering relativistic accretion disks and Einstein rings.

- **Paclet Repository:** https://resources.wolframcloud.com/PacletRepository/resources/ArnoudBuzing/EventHorizonLink/
- **Video Animation Gallery:** https://www.wolframcloud.com/obj/arnoudbuzing/event-horizon-link/index.html
- **Source Repository:** https://github.com/arnoudbuzing/event-horizon-link

*(Includes compiled binaries for `MacOSX-ARM64`, `Windows-x86-64`, and `Linux-x86-64`.)*

---

## Installation

You can install and load the paclet directly from the Wolfram Language Paclet Repository:

```wl
PacletInstall["ArnoudBuzing/EventHorizonLink"]
Needs["ArnoudBuzing`EventHorizonLink`"]
```

---

## 1. Characteristic Radii of Schwarzschild and Kerr Black Holes

In general relativity, an uncharged black hole is completely characterized by two parameters: its mass $M$ and its dimensionless spin $a^* = J / M^2 \in [-1, 1]$. Working in geometric units ($G = c = 1$), `BlackHoleProperties` returns an `Association` of the key physical radii—the outer and inner horizons, the equatorial ergosphere, the prograde and retrograde photon orbits, the innermost stable circular orbits (ISCO), and the critical impact parameter:

```wl
BlackHoleProperties[1.0]
BlackHoleProperties[1.0, 0.98]
```

For a non-rotating Schwarzschild black hole ($a^* = 0$), the event horizon sits at $2M$, the unstable photon sphere sits at $3M$, and the ISCO sits at $6M$. Because `BlackHoleProperties` returns a standard Wolfram Language `Association`, it takes just one line to see how spin reshapes these radii as $a^* \to 1$:

```wl
Plot[
  {
    BlackHoleProperties[1, a]["OuterHorizon"],
    BlackHoleProperties[1, a]["ProgradePhotonOrbit"],
    BlackHoleProperties[1, a]["ProgradeISCO"],
    BlackHoleProperties[1, a]["RetrogradeISCO"]
  },
  {a, 0, 0.999},
  PlotLegends -> {"Outer Horizon", "Prograde Photon Orbit", "Prograde ISCO", "Retrograde ISCO"},
  AxesLabel -> {"Spin a*", "Radius / M"},
  PlotStyle -> Thick
]
```

As spin increases, frame dragging pulls the outer horizon inward toward $M$ and allows prograde matter in an accretion disk to orbit much closer to the black hole before plunging in, while pushing retrograde orbits outward toward $9M$.

---

## 2. Gravitational Deflection and Photon Capture

Near a black hole, light rays follow curved null geodesics rather than straight lines. In Schwarzschild spacetime, incoming light rays with impact parameter $|b| < 3\sqrt{3}\,M \approx 5.196\,M$ are captured by the event horizon, while rays outside that threshold are deflected and escape—with near-critical rays looping around the unstable photon sphere at $r = 3M$.

`BlackHoleGeodesicPlot` visualizes a bundle of incoming rays together with the event horizon ($2M$), photon sphere ($3M$), and ISCO ($6M$):

```wl
BlackHoleGeodesicPlot[1.0, ImageSize -> 600]
```

![Schwarzschild Null Geodesics](https://raw.githubusercontent.com/arnoudbuzing/event-horizon-link/main/images/geodesic_plot.png)

If you want to analyze the trajectories quantitatively, `TraceNullGeodesic` returns the raw `{x, y}` coordinates of any individual ray. That makes it easy to compare the exact general-relativistic bending angle against Einstein's famous weak-field approximation $\Delta\phi \approx 4M/b$:

```wl
Module[{bs = Range[5.5, 20.0, 0.5], exactAngles},
  exactAngles = Table[
    Module[{pts = TraceNullGeodesic[1.0, b, "StartX" -> 50.0, "MaxSteps" -> 4000], v},
      v = pts[[-1]] - pts[[-2]];
      Abs[ArcTan[v[[1]], v[[2]]]]
    ],
    {b, bs}
  ];
  ListLinePlot[
    {Transpose[{bs, exactAngles}], Transpose[{bs, 4.0 / bs}]},
    PlotLegends -> {"Exact GR Geodesic", "Einstein 4M/b"},
    AxesLabel -> {"Impact Parameter b / M", "Deflection (rad)"},
    PlotStyle -> Thick
  ]
]
```

Far from the black hole ($b \gg M$), the two curves match closely; as $b$ approaches the critical capture radius $3\sqrt{3}\,M$, the exact deflection diverges as photons begin orbiting the photon sphere.

---

## 3. Raytracing Schwarzschild and Rotating Kerr Black Holes

`BlackHoleRender` traces light rays backward from a virtual observer through curved Schwarzschild or rotating Kerr spacetime (in Boyer–Lindquist coordinates) and returns a native Wolfram Language `Image`.

Even for a non-rotating Schwarzschild black hole, gravitational lensing bends light from the far side of the accretion disk over the top and underneath the shadow, producing a glowing halo and a crisp secondary photon ring:

```wl
BlackHoleRender[ImageSize -> {720, 405}, "Inclination" -> 14.0]
```

![Schwarzschild Black Hole Render](https://raw.githubusercontent.com/arnoudbuzing/event-horizon-link/main/images/black_hole_render.png)

Turning up the spin parameter `"Spin"` reveals two signature effects of rotating Kerr spacetime:

1. **Frame dragging** shifts the black hole shadow sideways and flattens its prograde edge into a characteristic **D shape**.
2. **Relativistic Doppler beaming** dramatically brightens and blueshifts the approaching side of the accretion disk while dimming and redshifting the receding side.

```wl
BlackHoleRender[
  ImageSize -> {720, 405},
  "Spin" -> 0.98,
  "Inclination" -> 12.0,
  "CameraDistance" -> 16.0
]
```

![Rotating Kerr Black Hole (a* = 0.98)](https://raw.githubusercontent.com/arnoudbuzing/event-horizon-link/main/images/kerr_spin_098.png)

Because `BlackHoleRender` returns a standard `Image` in a fraction of a second, you can sweep across spin values or viewing inclinations directly with `Table` and `GraphicsRow`, or wrap it in `Manipulate`:

```wl
GraphicsRow[
  Table[
    Labeled[
      BlackHoleRender[
        ImageSize -> {320, 180},
        "Spin" -> a,
        "Inclination" -> 10.0,
        "CameraDistance" -> 16.0
      ],
      "a* = " <> ToString[a],
      Top
    ],
    {a, {0.0, 0.85, 0.98}}
  ],
  ImageSize -> 720
]
```

```wl
Manipulate[
  BlackHoleRender[
    ImageSize -> {480, 270},
    "Spin" -> spin,
    "Inclination" -> inc,
    "CameraDistance" -> 17.0
  ],
  {{spin, 0.95, "Spin a*"}, -0.99, 0.99, 0.05},
  {{inc, 12.0, "Inclination (deg)"}, 2.0, 80.0, 2.0}
]
```

---

## 4. Custom Skyboxes and Einstein Rings

`BlackHoleRender` also accepts any equirectangular Wolfram Language `Image` via `"BackgroundImage"`, and you can turn off the accretion disk with `"AccretionDisk" -> False` to isolate pure gravitational lensing.

Here is a quick celestial coordinate grid with a bright source placed directly behind the black hole (`{180, 90}`), which curved spacetime stretches into a complete 360-degree **Einstein ring**:

```wl
sky = Rasterize[
  Graphics[
    {
      {RGBColor[0.04, 0.06, 0.14], Rectangle[{0, 0}, {360, 180}]},
      {RGBColor[0.35, 0.65, 0.95, 0.6],
        Table[Line[{{x, 0}, {x, 180}}], {x, 0, 360, 15}],
        Table[Line[{{0, y}, {360, y}}], {y, 15, 165, 15}]
      },
      {RGBColor[0.95, 0.78, 0.35, 0.75],
        Line[{{0, 90}, {360, 90}}],
        Line[{{180, 0}, {180, 180}}]
      },
      {RGBColor[1.0, 0.65, 0.25, 0.55], Disk[{180, 90}, 10]},
      {RGBColor[1.0, 0.95, 0.8], Disk[{180, 90}, 3.5]}
    },
    PlotRange -> {{0, 360}, {0, 180}},
    PlotRangePadding -> 0,
    ImagePadding -> 0,
    AspectRatio -> 1/2
  ],
  RasterSize -> {1024, 512}
];

BlackHoleRender[
  ImageSize -> {720, 405},
  "Inclination" -> 0.0,
  "AccretionDisk" -> False,
  "BackgroundImage" -> sky
]
```

![Gravitational Lensing Einstein Ring](https://raw.githubusercontent.com/arnoudbuzing/event-horizon-link/main/images/lensing_skybox_einstein_ring.png)

You can also combine a custom skybox with a spinning Kerr black hole and its accretion disk (`"Spin" -> 0.98`, `"AccretionDisk" -> True`) to watch frame dragging twist the Einstein ring and background grid right behind the disk:

![Rotating Kerr Black Hole with Lensed Skybox](https://raw.githubusercontent.com/arnoudbuzing/event-horizon-link/main/images/kerr_skybox_disk.png)

---

## Ideas and Feedback

Thoughts, questions, and feature suggestions are welcome. Possible next additions include:

- Massive-particle (timelike) orbits such as perihelion precession and zoom-whirl trajectories
- Additional platform builds (`MacOSX-x86-64`, `Linux-ARM64`, `Windows-ARM64`)
- Custom accretion disk temperature and emission profiles

Feel free to try it out via `PacletInstall["ArnoudBuzing/EventHorizonLink"]` and share any renders or experiments!
