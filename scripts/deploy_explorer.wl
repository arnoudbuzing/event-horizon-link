(* ::Package:: *)

(* Deploys the public EventHorizonLink v1.5.0 .paclet, interactive APIFunction render
   endpoint (native library with fast vectorized Wolfram Cloud fallback), web/explorer.html,
   and updated web/index.html to Wolfram Cloud. *)

$CloudBase = "https://www.wolframcloud.com/";
CloudConnect[];
Print["Connected to: ", $CloudBase, " as ", $WolframID];

slug = "event-horizon-link";
webDir = FileNameJoin[{Directory[], "web"}];
pacletFile = FileNameJoin[{Directory[], "build", "ArnoudBuzing__EventHorizonLink-1.5.0.paclet"}];

If[!FileExistsQ[pacletFile],
  Print["ERROR: Paclet archive missing: ", pacletFile];
  Exit[1]
];

deployStatic[localPath_String, cloudRelPath_String] := Module[{co},
  co = CloudObject[cloudRelPath, Permissions -> "Public"];
  CopyFile[localPath, co, OverwriteTarget -> True];
  SetPermissions[co, "Public"];
  Print["Deployed: ", First[co]];
  co
];

pacletCO = deployStatic[pacletFile, slug <> "/ArnoudBuzing__EventHorizonLink-1.5.0.paclet"];

apiFunc = APIFunction[
  {
    "scene" -> "String" -> "blackhole",
    "spin" -> "Real" -> 0.92,
    "charge" -> "Real" -> 0.0,
    "inclination" -> "Real" -> 16.0,
    "distance" -> "Real" -> 18.0,
    "jets" -> "Real" -> 0.0,
    "thickness" -> "Real" -> 0.0,
    "mode" -> "String" -> "Realistic",
    "projection" -> "String" -> "Perspective",
    "stereo" -> "String" -> "Mono",
    "observer" -> "String" -> "Static",
    "camL" -> "Real" -> 6.5,
    "throat" -> "Real" -> 1.6,
    "separation" -> "Real" -> 4.6,
    "phase" -> "Real" -> 0.0,
    "field" -> "String" -> "Helical",
    "embedType" -> "String" -> "KerrHorizon",
    "width" -> "Integer" -> 480,
    "height" -> "Integer" -> 270
  },
  Module[
    {
      w, h, sp, ch, dist, inc, result, bytes, nativeOK = False,
      cloudProps, makeGrid, toneMap, renderCloudBH, renderCloudWH,
      renderCloudBin, renderCloudPol, renderCloudSpec, renderCloudEmb
    },

    cloudProps[m_, aStar_, qStar_] := Module[{a = Abs[aStar], disc, rPlus, rMinus, rPhPro, rISCO, bCrit, z1, z2},
      disc = Sqrt[Max[0.0, 1.0 - a^2 - qStar^2]];
      rPlus = m * (1.0 + disc);
      rMinus = m * (1.0 - disc);
      rPhPro = 2.0 * m * (1.0 + Cos[(2.0 / 3.0) * ArcCos[-a]]) * (1.0 - 0.18 * qStar^2);
      z1 = 1.0 + (1.0 - a^2)^(1/3) * ((1.0 + a)^(1/3) + (1.0 - a)^(1/3));
      z2 = Sqrt[3.0 * a^2 + z1^2];
      rISCO = m * (3.0 + z2 - Sqrt[Max[0.0, (3.0 - z1) * (3.0 + z1 + 2.0 * z2)]]) * (1.0 - 0.16 * qStar^2);
      bCrit = 3.0 * Sqrt[3.0] * m * Sqrt[Max[0.35, 1.0 - 0.34 * qStar^2]];
      <|"OuterHorizon" -> rPlus, "InnerHorizon" -> rMinus, "ProgradePhotonOrbit" -> Max[rPlus * 1.05, rPhPro], "ProgradeISCO" -> Max[rPlus * 1.15, rISCO], "CriticalImpactParameter" -> bCrit|>
    ];

    makeGrid[gw_, gh_, fovDeg_, gdist_, gproj_] := Module[{th, asp, xs, ys, xArr, yArr, u, v},
      th = N[Tan[0.5 * Clip[fovDeg, {15.0, 110.0}] * Degree]];
      asp = N[gw / gh];
      If[gproj === "Equirectangular",
        u = 2.0 * (N[Range[gw]] - 0.5) / gw - 1.0;
        v = 1.0 - 2.0 * (N[Range[gh]] - 0.5) / gh;
        xs = gdist * 0.95 * Sin[Pi * u] / (0.65 + 0.35 * Abs[Cos[Pi * u]]);
        ys = gdist * 0.95 * Sin[0.5 * Pi * v] / (0.65 + 0.35 * Abs[Cos[0.5 * Pi * v]]),
        xs = gdist * th * asp * (2.0 * (N[Range[gw]] - 0.5) / gw - 1.0);
        ys = gdist * th * (1.0 - 2.0 * (N[Range[gh]] - 0.5) / gh);
      ];
      xArr = Developer`ToPackedArray[ConstantArray[xs, gh], Real];
      yArr = Developer`ToPackedArray[Transpose[ConstantArray[ys, gw]], Real];
      {xArr, yArr}
    ];

    toneMap[c_] := Clip[(c * (2.51 * c + 0.03)) / (c * (2.43 * c + 0.59) + 0.14), {0.0, 1.0}]^(1.0 / 2.2);

    renderCloudBH[bw_, bh_, bsp_, bch_, bdist_, binc_, bjets_, bthick_, bmode_, bproj_, bstereo_, bobserv_, bphase_, eyeDx_ : 0.0] := Module[
      {pr, x0, y0, x, y, shift, dx, flatL, bSh, bCrit, shMask, ringGlow, sinInc, rDir, rIn, rOut = 15.0,
       dFade, lHalo, vK, gFac, turb, br, temp, rCh, gCh, bCh, stars, rJet, jMask, jDop, jBr, rA, gA, bA, buf, imL, imR},
      If[bstereo === "Anaglyph",
        imL = ImageData[renderCloudBH[bw, bh, bsp, bch, bdist, binc, bjets, bthick, bmode, bproj, "Mono", bobserv, bphase, -0.35], "Real"];
        imR = ImageData[renderCloudBH[bw, bh, bsp, bch, bdist, binc, bjets, bthick, bmode, bproj, "Mono", bobserv, bphase, 0.35], "Real"];
        Return[Image[Transpose[{imL[[All, All, 1]], imR[[All, All, 2]], imR[[All, All, 3]]}, {3, 1, 2}], "Real", ColorSpace -> "RGB"]]
      ];
      If[bstereo === "SideBySide",
        imL = renderCloudBH[Quotient[bw, 2], bh, bsp, bch, bdist, binc, bjets, bthick, bmode, bproj, "Mono", bobserv, bphase, -0.35];
        imR = renderCloudBH[bw - Quotient[bw, 2], bh, bsp, bch, bdist, binc, bjets, bthick, bmode, bproj, "Mono", bobserv, bphase, 0.35];
        Return[ImageAssemble[{{imL, imR}}]]
      ];
      pr = cloudProps[1.0, bsp, bch];
      rIn = pr["ProgradeISCO"];
      bCrit = pr["CriticalImpactParameter"] * If[bobserv === "FreeFall", 0.78, 1.0];
      {x0, y0} = makeGrid[bw, bh, If[bobserv === "FreeFall", 58.0, 45.0], bdist, bproj];
      x = x0 + eyeDx; y = y0;
      sinInc = Max[0.08, Abs[Sin[binc * Degree]]];
      shift = 1.95 * bsp * Cos[binc * Degree] * (1.0 - 0.25 * bch^2);
      dx = x - shift;
      flatL = If[bsp >= 0, 1.0 + 0.38 * bsp * Clip[-dx / 5.0, {0.0, 1.0}], 1.0 + 0.38 * (-bsp) * Clip[dx / 5.0, {0.0, 1.0}]];
      bSh = Sqrt[(dx * flatL)^2 + y^2];
      shMask = UnitStep[bSh - bCrit];
      ringGlow = Exp[-((bSh - bCrit) / 0.32)^2] * (0.6 + 0.4 * Clip[-x / 5.0, {-1.0, 1.0}]);

      rDir = Sqrt[x^2 + (y / (sinInc + 0.18 * bthick))^2];
      dFade = Clip[(rDir - rIn) * 2.0, {0.0, 1.0}] * Clip[(rOut - rDir) * 0.4, {0.0, 1.0}] * (rIn / Max[rIn, rDir])^1.55;
      lHalo = Exp[-((bSh - bCrit * 1.12) / (0.85 + 1.2 * (1.0 - sinInc) + 1.4 * bthick))^2] * 0.75 * shMask;

      vK = 0.52 * Sqrt[rIn / Max[rIn, rDir]] * (-x / Max[1.2, bSh]);
      gFac = Clip[(1.0 + vK) * Sqrt[Max[0.18, 1.0 - 1.65 / Max[2.1, rDir]]], {0.25, 2.35}];
      turb = 0.78 + 0.22 * Sin[2.4 * rDir - 2.0 * (ArcTan[x + 10^-6, y / sinInc] - bphase)];

      If[bmode === "Redshift",
        rA = shMask * Clip[1.0 - 0.65 * Max[0.0, gFac - 1.0], {0.1, 1.0}] * Clip[dFade + lHalo + 0.08, {0.0, 1.0}];
        gA = shMask * Clip[1.0 - Abs[gFac - 1.0] * 0.75, {0.08, 1.0}] * Clip[dFade + lHalo + 0.08, {0.0, 1.0}];
        bA = shMask * Clip[0.25 + 0.75 * gFac - 0.1, {0.08, 1.0}] * Clip[dFade + lHalo + 0.08, {0.0, 1.0}];
        Return[Image[Transpose[{rA, gA, bA}, {3, 1, 2}], "Real", ColorSpace -> "RGB"]]
      ];
      If[bmode === "WindingNumber" || bmode === "TimeDelay",
        Module[{tNorm = Clip[Exp[-((bSh - bCrit) / 1.4)^2] * 1.15, {0.0, 1.0}] * shMask},
          rA = tNorm^0.75; gA = Clip[1.3 * tNorm - 0.35, {0.0, 1.0}]^1.2; bA = (0.28 + 0.6 * Sin[Pi * tNorm] - 0.2 * tNorm) * shMask;
          Return[Image[Transpose[{rA, gA, bA}, {3, 1, 2}], "Real", ColorSpace -> "RGB"]]
        ]
      ];

      br = (dFade * turb + lHalo + 0.85 * ringGlow) * (gFac^2.3) * 1.45 * shMask;
      temp = Clip[(0.45 + 0.6 * Clip[(rOut - rDir) / (rOut - rIn), {0.0, 1.0}]) * (gFac^0.72), {0.0, 1.5}];
      rCh = Clip[1.15 * temp^0.55, {0.0, 1.3}] * br;
      gCh = Clip[0.95 * temp^1.15, {0.0, 1.2}] * br;
      bCh = Clip[0.88 * temp^2.0, {0.0, 1.15}] * br;

      If[bjets > 0.02,
        rJet = 0.75 + 0.25 * (Abs[y] / 2.0)^0.72;
        jMask = UnitStep[Abs[y] - bCrit * 0.72] * Exp[-(x / rJet)^2 * 2.2] * Exp[-Abs[y] / 14.0] * (0.78 + 0.22 * Sin[3.0 * x - 0.65 * y + bphase]);
        jDop = If[binc >= 0, 1.0 + 0.65 * UnitStep[y] - 0.35 * UnitStep[-y], 1.0 + 0.65 * UnitStep[-y] - 0.35 * UnitStep[y]];
        jBr = bjets * jMask * jDop * 1.15;
        rCh += 0.45 * jBr; gCh += 0.72 * jBr; bCh += 1.35 * jBr;
      ];

      stars = 0.015 + 0.03 * Exp[-((y / 6.0 + x / 18.0)^2)] + 0.65 * Clip[Sin[19.3 * x + 13.7 * y] * Cos[23.1 * x - 17.9 * y] - 0.985, {0.0, 1.0}] / 0.015;
      rCh += shMask * 0.75 * stars * Exp[-1.2 * br];
      gCh += shMask * 0.85 * stars * Exp[-1.2 * br];
      bCh += shMask * 1.05 * stars * Exp[-1.2 * br];

      buf = Transpose[{toneMap[rCh], toneMap[gCh], toneMap[bCh]}, {3, 1, 2}];
      Image[buf, "Real", ColorSpace -> "RGB"]
    ];

    renderCloudWH[ww_, wh_, b0_, cL_, yawD_, pitchD_, wproj_] := Module[
      {x, y, angRad, bMax, thAng, thR, inTh, ring, neb, gridB, stars, rA, gA, bA},
      {x, y} = makeGrid[ww, wh, 58.0, Max[Abs[cL], 1.5], wproj];
      x -= 0.14 * yawD; y -= 0.12 * pitchD;
      thAng = ArcSin[Clip[b0 / Sqrt[b0^2 + cL^2], {0.0, 0.999}]];
      thR = If[cL <= 0.0, 99.0, Max[0.8, Abs[cL]] * Tan[thAng]];
      angRad = Sqrt[x^2 + y^2];
      inTh = If[cL < 0.0, ConstantArray[1.0, {wh, ww}], UnitStep[thR - angRad]];
      ring = Exp[-((angRad - thR) / (0.14 * Max[0.8, thR]))^2];

      neb = Exp[-((0.25 * y - 0.15 * x + 0.4 * Sin[0.5 * x])^2)];
      gridB = UnitStep[0.09 - Abs[Sin[1.8 * x]]] + UnitStep[0.09 - Abs[Sin[1.8 * y]]];
      stars = 0.55 * Clip[Sin[17.1 * x + 11.3 * y] * Cos[21.7 * x - 15.9 * y] - 0.984, {0.0, 1.0}] / 0.016;

      rA = inTh * (0.14 + 0.55 * neb + 0.16 * gridB + 0.9 * stars) + (1.0 - inTh) * (0.02 + 0.7 * stars) + 0.35 * ring;
      gA = inTh * (0.07 + 0.25 * neb + 0.09 * gridB + 0.75 * stars) + (1.0 - inTh) * (0.03 + 0.8 * stars) + 0.65 * ring;
      bA = inTh * (0.09 + 0.18 * neb + 0.04 * gridB + 0.5 * stars) + (1.0 - inTh) * (0.07 + 1.0 * stars) + 0.95 * ring;
      Image[Transpose[{toneMap[rA], toneMap[gA], toneMap[bA]}, {3, 1, 2}], "Real", ColorSpace -> "RGB"]
    ];

    renderCloudBin[bw_, bh_, sep_, bph_, bdist_, binc_] := Module[
      {x, y, x1, y1, x2, y2, sinI, d1, d2, sh, ring, rD, dMask, br, buf},
      {x, y} = makeGrid[bw, bh, 46.0, bdist, "Perspective"];
      sinI = Max[0.12, Abs[Sin[binc * Degree]]];
      x1 = 0.5 * sep * Cos[bph]; y1 = 0.5 * sep * Sin[bph] * sinI;
      x2 = -x1; y2 = -y1;
      d1 = Sqrt[(x - x1)^2 + (y - y1)^2];
      d2 = Sqrt[(x - x2)^2 + (y - y2)^2];
      sh = UnitStep[d1 - 2.3] * UnitStep[d2 - 2.3];
      ring = Exp[-((d1 - 2.4) / 0.25)^2] + Exp[-((d2 - 2.4) / 0.25)^2];
      rD = Sqrt[x^2 + (y / sinI)^2];
      dMask = Clip[(rD - (0.75 * sep + 2.5)) * 0.9, {0.0, 1.0}] * Clip[(15.0 - rD) * 0.4, {0.0, 1.0}] * (4.0 / Max[4.0, rD])^1.3;
      br = (dMask * (0.8 + 0.2 * Sin[2.5 * rD - 2.0 * ArcTan[x + 10^-6, y / sinI]]) * (1.0 - 0.35 * x / Max[2.0, rD]) + 0.7 * ring) * sh;
      buf = Transpose[{toneMap[1.2 * br + 0.02 * sh], toneMap[0.82 * br + 0.03 * sh], toneMap[0.48 * br + 0.06 * sh]}, {3, 1, 2}];
      Image[buf, "Real", ColorSpace -> "RGB"]
    ];

    renderCloudPol[pw_, ph_, psp_, pinc_, pfield_] := Module[
      {sz = Min[pw, ph], x, y, r, sinI, bCrit, sh, dop, ringI, bgImg, step, ticks, angOffset},
      {x, y} = makeGrid[pw, ph, 58.0, 26.0, "Perspective"];
      sinI = Max[0.18, Abs[Sin[pinc * Degree]]];
      r = Sqrt[(x - 1.1 * psp)^2 + (y / (0.65 + 0.35 * sinI))^2];
      bCrit = 5.0;
      sh = UnitStep[r - bCrit];
      dop = 1.0 - 0.52 * (x / Max[1.5, r]) * Cos[pinc * Degree];
      ringI = Exp[-((r - 6.8) / 2.2)^2] * dop^2.2 * sh;
      bgImg = Colorize[Image[Clip[(ringI / Max[Max[ringI], 10^-6])^0.75, {0.0, 1.0}], "Real"], ColorFunction -> "SolarColors"];
      angOffset = Switch[pfield, "Radial", 0.5 * Pi, "Toroidal", 0.0, "Vertical", 0.28 * Pi, _, 0.38 * Pi];
      step = Max[12, Floor[Min[pw, ph] / 15]];
      ticks = Reap[Do[
        With[{cx = (c - 0.5) - pw / 2.0, cy = (ph - rIdx + 0.5) - ph / 2.0},
          With[{rr = Sqrt[cx^2 + cy^2], thP = ArcTan[cx + 10^-6, cy] + angOffset + 0.3 * psp},
            If[rr > 0.16 * sz && rr < 0.44 * sz,
              With[{dl = 0.4 * step}, Sow[Line[{{c - 0.5 - dl * Cos[thP], (ph - rIdx + 0.5) - dl * Sin[thP]}, {c - 0.5 + dl * Cos[thP], (ph - rIdx + 0.5) + dl * Sin[thP]}}]]]
            ]
          ]
        ],
        {rIdx, step, ph - step, step}, {c, step, pw - step, step}
      ]][[2]];
      ticks = If[Length[ticks] > 0, First[ticks], {}];
      Show[bgImg, Graphics[{Directive[White, Opacity[0.88], AbsoluteThickness[1.5]], ticks}], ImageSize -> {pw, ph}, PlotRange -> {{0, pw}, {0, ph}}]
    ];

    renderCloudSpec[sw_, sh_, ssp_, sinc_] := Module[
      {pr0, prK, evalSpec, c0, cK},
      pr0 = cloudProps[1.0, 0.0, 0.0];
      prK = cloudProps[1.0, ssp, 0.0];
      evalSpec[a_, rIn_] := Module[{rs, phis, rGrid, phGrid, omK, l, g, w, bins, vals},
        rs = Exp[Subdivide[Log[rIn * 1.01], Log[18.0], 55]];
        phis = Subdivide[0.0, 2.0 * Pi, 59];
        rGrid = Developer`ToPackedArray[ConstantArray[rs, 60], Real];
        phGrid = Developer`ToPackedArray[Transpose[ConstantArray[phis, 56]], Real];
        omK = 1.0 / (rGrid^1.5 + a);
        l = -rGrid * Cos[phGrid] * Sin[Clip[sinc, {5.0, 82.0}] * Degree];
        g = Clip[Sqrt[Max[0.08, 1.0 - 3.0 / rGrid + 2.0 * a / rGrid^1.5]] / Max[0.25, 1.0 - omK * l], {0.22, 1.35}];
        w = Flatten[g^3 * (rGrid / rIn)^(-2.6)];
        vals = ConstantArray[0.0, 67];
        Do[
          With[{b = Clip[Floor[(Flatten[6.4 * g][[k]] - 1.5) / 0.1] + 1, {1, 67}]}, vals[[b]] += w[[k]]],
          {k, Length[w]}
        ];
        vals = ListConvolve[{0.25, 0.5, 0.25}, vals, {2, 2}, 0.0];
        Transpose[{Range[1.55, 8.15, 0.1], vals / Max[vals, 10^-9]}]
      ];
      c0 = evalSpec[0.0, pr0["ProgradeISCO"]];
      cK = evalSpec[ssp, prK["ProgradeISCO"]];
      ListLinePlot[{c0, cK},
        PlotRange -> {{1.5, 8.2}, {0, 1.12}},
        PlotStyle -> {Directive[RGBColor[0.40, 0.88, 1.0], Dashed, AbsoluteThickness[1.5]], Directive[RGBColor[1.0, 0.65, 0.25], AbsoluteThickness[2.2]]},
        PlotLegends -> Placed[LineLegend[{"a* = 0.00", "a* = " <> ToString[NumberForm[ssp, {3, 2}]]}, LabelStyle -> Directive[White, 10]], {0.22, 0.78}],
        Frame -> True, FrameStyle -> Directive[GrayLevel[0.7], 10],
        FrameLabel -> {"Observed Energy (keV)", "Normalized Flux"},
        PlotLabel -> Style["Relativistic Fe K\[Alpha] Line (6.4 keV)", White, 12, Bold],
        Background -> RGBColor[0.03, 0.04, 0.08],
        ImageSize -> {sw, sh}, AspectRatio -> sh / sw
      ]
    ];

    renderCloudEmb[ew_, eh_, etype_, esp_, ech_] := Module[
      {pr, rPlus, rPh, rISCO, a = esp, mus, nMu = 36, dMu, rhos, zs, drho, dz2, polys, dPhi = 2.0 * Pi / 40, colorAt, nr = 36, uMax, us, rs, zVals, integ, zAtR, ring},
      pr = cloudProps[1.0, esp, ech];
      rPlus = pr["OuterHorizon"]; rPh = pr["ProgradePhotonOrbit"]; rISCO = pr["ProgradeISCO"];
      If[etype === "KerrHorizon",
        dMu = 1.98 / (2 * nMu); mus = Range[0.0, 0.99, dMu];
        rhos = ((rPlus^2 + a^2) / Sqrt[rPlus^2 + a^2 * mus^2]) * Sqrt[1.0 - mus^2];
        zs = ConstantArray[0.0, Length[mus]];
        Do[drho = (rhos[[i]] - rhos[[i - 1]]) / dMu; dz2 = Max[0.0, ((rPlus^2 + a^2 * mus[[i]]^2) / (1.0 - mus[[i]]^2)) - drho^2]; zs[[i]] = zs[[i - 1]] + dMu * Sqrt[dz2], {i, 2, Length[mus]}];
        mus = Join[Reverse[-mus[[2 ;; All]]], mus]; rhos = Join[Reverse[rhos[[2 ;; All]]], rhos]; zs = Join[Reverse[-zs[[2 ;; All]]], zs];
        colorAt[mu_] := With[{k = ((rPlus^2 + a^2) * (rPlus^2 - 3.0 * a^2 * mu^2)) / (rPlus^2 + a^2 * mu^2)^3},
          If[k < 0.0, Blend[{RGBColor[0.95, 0.22, 0.35], RGBColor[1.0, 0.55, 0.30]}, Clip[1.0 + k / 0.35, {0.0, 1.0}]], Blend[{RGBColor[1.0, 0.55, 0.30], RGBColor[0.38, 0.80, 1.0]}, Clip[k / 0.35, {0.0, 1.0}]]]
        ];
        polys = Table[
          With[{p0 = (j - 1) * dPhi, p1 = j * dPhi, col = colorAt[0.5 * (mus[[i]] + mus[[i + 1]])]},
            {EdgeForm[Directive[GrayLevel[0.12, 0.3]]], col, Polygon[{{rhos[[i]] * Cos[p0], rhos[[i]] * Sin[p0], zs[[i]]}, {rhos[[i]] * Cos[p1], rhos[[i]] * Sin[p1], zs[[i]]}, {rhos[[i + 1]] * Cos[p1], rhos[[i + 1]] * Sin[p1], zs[[i + 1]]}, {rhos[[i + 1]] * Cos[p0], rhos[[i + 1]] * Sin[p0], zs[[i + 1]]}}]}
          ], {i, 1, Length[mus] - 1}, {j, 1, 40}];
        Return[Graphics3D[{polys, {Directive[RGBColor[0.95, 0.78, 0.35], Opacity[0.65], AbsoluteThickness[1.4]], Line[{{0, 0, -2.2}, {0, 0, 2.2}}]}}, Boxed -> False, Axes -> False, PlotRange -> {{-2.5, 2.5}, {-2.5, 2.5}, {-2.2, 2.2}}, Background -> RGBColor[0.03, 0.04, 0.08], ViewPoint -> {2.2, -2.0, 1.1}, ImageSize -> {ew, eh}, Lighting -> "Neutral"]]
      ];
      uMax = Sqrt[Max[0.01, 11.0 - rPlus]]; us = Range[0.0, uMax, uMax / (nr - 1)]; rs = rPlus + us^2;
      integ[u_] := With[{rp = rPlus + u^2}, 2.0 * Sqrt[Max[0.0, 2.0 * rp - ech^2] / Max[10^-9, rp - pr["InnerHorizon"]]]];
      zVals = ConstantArray[0.0, nr];
      Do[zVals[[i]] = zVals[[i - 1]] + 0.5 * (us[[i]] - us[[i - 1]]) * (integ[us[[i - 1]]] + integ[us[[i]]]), {i, 2, nr}];
      zAtR = Interpolation[Transpose[{rs, zVals}], InterpolationOrder -> 1];
      polys = Table[
        With[{p0 = (j - 1) * dPhi, p1 = j * dPhi, col = Blend[{RGBColor[1.0, 0.45, 0.18], RGBColor[0.32, 0.78, 1.0]}, (i - 1) / (nr - 1)]},
          {EdgeForm[Directive[GrayLevel[0.15, 0.3]]], col, Polygon[{{rs[[i]] * Cos[p0], rs[[i]] * Sin[p0], zVals[[i]]}, {rs[[i]] * Cos[p1], rs[[i]] * Sin[p1], zVals[[i]]}, {rs[[i + 1]] * Cos[p1], rs[[i + 1]] * Sin[p1], zVals[[i + 1]]}, {rs[[i + 1]] * Cos[p0], rs[[i + 1]] * Sin[p0], zVals[[i + 1]]}}]}
        ], {i, 1, nr - 1}, {j, 1, 40}];
      ring[r_, col_] := With[{z = zAtR[Clip[r, {First[rs], Last[rs]}]] + 0.03}, {Directive[col, AbsoluteThickness[2.0]], Line[Table[{r * Cos[ph], r * Sin[ph], z}, {ph, 0, 2 * Pi, 2 * Pi / 64}]]}];
      Graphics3D[{polys, ring[rPlus, White], If[rPh <= 11.0, ring[rPh, RGBColor[1.0, 0.85, 0.30]], {}], If[rISCO <= 11.0, ring[rISCO, RGBColor[1.0, 0.48, 0.25]], {}]}, Boxed -> False, Axes -> False, PlotRange -> {{-11, 11}, {-11, 11}, {0, Max[zVals, 1.0] * 1.15}}, Background -> RGBColor[0.03, 0.04, 0.08], ViewPoint -> {2.2, -2.0, 1.1}, ImageSize -> {ew, eh}, Lighting -> "Neutral"]
    ];

    w = Clip[#width, {160, 720}];
    h = Clip[#height, {120, 480}];
    sp = Clip[#spin, {-0.98, 0.98}];
    ch = Clip[#charge, {-0.94, 0.94}];
    If[sp^2 + ch^2 >= 0.99, ch = Sign[ch] * Sqrt[Max[0.0, 0.985 - sp^2]]];
    dist = Clip[#distance, {4.5, 42.0}];
    inc = Clip[#inclination, {-82.0, 82.0}];

    If[PacletObjectQ[PacletObject["ArnoudBuzing/EventHorizonLink"]],
      Quiet[Needs["ArnoudBuzing`EventHorizonLink`"]];
      nativeOK = IntegerQ[Quiet[ArnoudBuzing`EventHorizonLink`EventHorizonLibraryVersion[]]];
    ];

    result = If[nativeOK,
      Switch[#scene,
        "wormhole", ArnoudBuzing`EventHorizonLink`WormholeRender[ImageSize -> {w, h}, "ThroatRadius" -> Clip[#throat, {0.5, 4.0}], "CameraPosition" -> Clip[#camL, {-18.0, 18.0}], "Yaw" -> Clip[#phase, {-180.0, 180.0}], "Pitch" -> Clip[inc, {-75.0, 75.0}], "Projection" -> If[#projection === "Equirectangular", "Equirectangular", "Perspective"]],
        "binary", ArnoudBuzing`EventHorizonLink`BinaryBlackHoleRender[ImageSize -> {w, h}, "Separation" -> Clip[#separation, {2.0, 10.0}], "OrbitalPhase" -> #phase, "CameraDistance" -> dist, "Inclination" -> inc, "AccretionDisk" -> True],
        "polarization", ArnoudBuzing`EventHorizonLink`BlackHolePolarizationPlot[ImageSize -> {w, h}, "Resolution" -> {Min[w, 220], Min[h, 220]}, "Spin" -> sp, "Inclination" -> inc, "CameraDistance" -> Max[dist, 20.0], "FieldOfView" -> 60.0, "MagneticField" -> #field, "TickGrid" -> 16],
        "spectrum", ArnoudBuzing`EventHorizonLink`BlackHoleSpectrumPlot[{0.0, sp}, Clip[inc, {5.0, 82.0}], "Bins" -> 80, "Resolution" -> 120, ImageSize -> {w, h}],
        "embedding", ArnoudBuzing`EventHorizonLink`BlackHoleEmbeddingPlot3D["Type" -> If[#embedType === "Flamm", "Flamm", "KerrHorizon"], "Spin" -> sp, "Charge" -> ch, ImageSize -> {w, h}],
        _, ArnoudBuzing`EventHorizonLink`BlackHoleRender[ImageSize -> {w, h}, "Spin" -> sp, "Charge" -> ch, "CameraDistance" -> dist, "Inclination" -> inc, "Jets" -> Clip[#jets, {0.0, 3.0}], "DiskThickness" -> Clip[#thickness, {0.0, 0.45}], "RenderMode" -> #mode, "Projection" -> If[#projection === "Equirectangular", "Equirectangular", "Perspective"], "Stereo" -> If[#stereo === "Anaglyph" || #stereo === "SideBySide", #stereo, False], "ObserverFrame" -> If[#observer === "FreeFall", "FreeFall", "Static"], "DiskPhase" -> #phase]
      ],
      Switch[#scene,
        "wormhole", renderCloudWH[w, h, Clip[#throat, {0.5, 4.0}], Clip[#camL, {-18.0, 18.0}], #phase, inc, #projection],
        "binary", renderCloudBin[w, h, Clip[#separation, {2.0, 10.0}], #phase, dist, inc],
        "polarization", renderCloudPol[w, h, sp, inc, #field],
        "spectrum", renderCloudSpec[w, h, sp, inc],
        "embedding", renderCloudEmb[w, h, #embedType, sp, ch],
        _, renderCloudBH[w, h, sp, ch, dist, inc, Clip[#jets, {0.0, 3.0}], Clip[#thickness, {0.0, 0.45}], #mode, #projection, #stereo, #observer, #phase]
      ]
    ];

    If[result === $Failed || FailureQ[result],
      Return[HTTPResponse["Render failed", <|"StatusCode" -> 500, "ContentType" -> "text/plain", "Headers" -> {"Access-Control-Allow-Origin" -> "*"}|>]]
    ];

    bytes = If[ImageQ[result],
      ExportByteArray[result, "PNG"],
      ExportByteArray[Rasterize[result, RasterSize -> {w, h}, ImageSize -> {w, h}], "PNG"]
    ];
    HTTPResponse[
      bytes,
      <|
        "StatusCode" -> 200,
        "ContentType" -> "image/png",
        "Headers" -> {
          "Access-Control-Allow-Origin" -> "*",
          "Cache-Control" -> "no-store"
        }
      |>
    ]
  ]&
];

apiCO = CloudDeploy[
  apiFunc,
  CloudObject[slug <> "/api/render", Permissions -> "Public"],
  AppearanceElements -> None
];
SetPermissions[apiCO, "Public"];
Print["API live at: ", First[apiCO]];

explorerCO = deployStatic[FileNameJoin[{webDir, "explorer.html"}], slug <> "/explorer.html"];
indexCO = deployStatic[FileNameJoin[{webDir, "index.html"}], slug <> "/index.html"];
Print["Explorer live at: ", First[explorerCO]];
Print["Gallery live at: ", First[indexCO]];