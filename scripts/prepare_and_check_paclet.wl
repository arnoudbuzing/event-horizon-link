(* ::Package:: *)

(* Generates EventHorizonLink/ResourceDefinition.nb, patches landing-page sections,
   verifies DefinitionNotebookClient scraping, and runs CheckPaclet. *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];
Needs["PacletTools`"];

pacletDir = FileNameJoin[{Directory[], "EventHorizonLink"}];
defNBFile = FileNameJoin[{pacletDir, "ResourceDefinition.nb"}];
heroPath = FileNameJoin[{Directory[], "images", "kerr_spin_098.png"}];

If[!FileExistsQ[heroPath],
  Print["ERROR: Hero image missing at ", heroPath, ". Run scripts/render_preview.wl first."];
  Exit[1]
];
heroImg = Import[heroPath];

Print["Generating ResourceDefinition.nb..."];
UsingFrontEnd[
  Needs["PacletResource`DefinitionNotebook`"];
  Needs["DefinitionNotebookClient`"];
  Needs["Wolfram`PacletCICD`"];

  If[FileExistsQ[defNBFile], DeleteFile[defNBFile]];
  nbo = PacletResource`DefinitionNotebook`GeneratePacletDefinitionNotebook[
    PacletObject[File[pacletDir]],
    <|"FileName" -> defNBFile|>
  ];
  Scan[NotebookClose, Notebooks[]];
  nbExpr = If[Head[nbo] === Notebook, nbo, Import[defNBFile, "NB"]];
];

(* Helper: patch a TemplateGroupName cell group's body cells *)
replaceGroupBody[expr_, groupName_String, newBodyCells_List] :=
  expr /. Cell[CellGroupData[{header_Cell, ___}, state___], opts___] /;
    MemberQ[{opts}, TemplateGroupName -> groupName] ||
    MemberQ[List @@ header, TemplateGroupName -> groupName] :>
    Cell[CellGroupData[Prepend[newBodyCells, header], state], opts];

(* 1. HeroImage *)
heroCell = Cell[BoxData[ToBoxes[heroImg, StandardForm]], "Output"];
nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "HeroImage"]) :>
  Cell[CellGroupData[{h, heroCell}, st], opts];

(* 2. MainGuidePage *)
nbExpr = nbExpr /. c_Cell /; (!FreeQ[c, "MainGuideChooser"]) :>
  (c /. (TaggingRules -> rules_List) :>
    (TaggingRules -> Join[DeleteCases[rules, "MainGuidePageString" -> _], {"MainGuidePageString" -> "Documentation/English/Guides/EventHorizonLink.nb"}]));

(* 3. Categories *)
targetCats = {"Visualization & Graphics", "Higher Mathematical Computation"};
nbExpr = nbExpr /. CheckboxBox[False, {False, cat_}] /; MemberQ[targetCats, cat] :>
  CheckboxBox[cat, {False, cat}];

(* 4. LongDescription / Details / Keywords / Links *)
nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "LongDescription"]) :>
  Cell[CellGroupData[{
    h,
    Cell[
      "EventHorizonLink provides interactive black hole physics simulations directly in the Wolfram Language. Compute characteristic Schwarzschild and rotating Kerr radii, trace gravitationally lensed light rays around a photon sphere, and render relativistic black holes with Doppler-beamed accretion disks and lensed background skyboxes.",
      "Text"
    ]
  }, st], opts];

nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "Details"]) :>
  Cell[CellGroupData[{
    h,
    Cell["Computes exact outer and inner horizons, equatorial ergosphere, prograde and retrograde photon orbits, and innermost stable circular orbits in geometric units.", "Notes"],
    Cell["Integrates light-ray trajectories in Schwarzschild and rotating Kerr spacetimes, illustrating gravitational deflection, photon capture, and frame dragging.", "Notes"],
    Cell["Renders relativistic accretion disks with gravitational redshift, Doppler beaming, secondary photon rings, and optional equirectangular background skyboxes as native Wolfram Language images.", "Notes"]
  }, st], opts];

nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "Keywords"]) :>
  Cell[CellGroupData[{
    h,
    Cell["black hole", "Item"],
    Cell["general relativity", "Item"],
    Cell["Kerr metric", "Item"],
    Cell["Schwarzschild", "Item"],
    Cell["gravitational lensing", "Item"],
    Cell["accretion disk", "Item"],
    Cell["event horizon", "Item"]
  }, st], opts];

(* 5. ExampleNotebook: 8 college-level physics examples in proper Subsection CellGroupData groups *)
makeExCell[code_String] := Module[{held, inB, val, compactVal, outB},
  held = ToExpression[code, InputForm, HoldComplete];
  inB = Replace[held, HoldComplete[e_] :> MakeBoxes[e, StandardForm]];
  val = Quiet[ReleaseHold[held]];
  compactVal = val /. img_Image :> Image[img, "Byte"];
  outB = ToBoxes[compactVal, StandardForm];
  Cell[CellGroupData[{Cell[BoxData[inB], "Input"], Cell[BoxData[outB], "Output"]}, Open]]
];

makeSubSection[title_String, body_List] :=
  Cell[CellGroupData[Prepend[body, Cell[title, "Subsection"]], Open]];

exCells = {
  makeSubSection["Basic Examples", {
    Cell["In general relativity, an uncharged black hole is described by its mass M and dimensionless spin a* = J/M^2. In geometric units (G = c = 1), load the paclet and compare a non-rotating Schwarzschild black hole with a rapidly spinning Kerr black hole:", "Text"],
    makeExCell["Needs[\"ArnoudBuzing`EventHorizonLink`\"]"],
    makeExCell["BlackHoleProperties[1.0]"],
    makeExCell["BlackHoleProperties[1.0, 0.98]"],

    Cell["Render a non-rotating Schwarzschild black hole with a glowing accretion disk. Gravitational lensing bends light from the far side of the disk over and underneath the shadow:", "Text"],
    makeExCell["BlackHoleRender[ImageSize -> {420, 236}, \"Inclination\" -> 14.0]"]
  }],

  makeSubSection["Spin Dependence of Horizons and Orbits", {
    Cell["Sweep across dimensionless spin values directly in the Wolfram Language. As spin approaches 1, frame dragging pulls the outer horizon inward toward M and allows prograde matter to orbit much closer before plunging:", "Text"],
    makeExCell["Plot[{BlackHoleProperties[1, a][\"OuterHorizon\"], BlackHoleProperties[1, a][\"ProgradePhotonOrbit\"], BlackHoleProperties[1, a][\"ProgradeISCO\"], BlackHoleProperties[1, a][\"RetrogradeISCO\"]}, {a, 0, 0.999}, PlotLegends -> {\"Outer Horizon\", \"Prograde Photon Orbit\", \"Prograde ISCO\", \"Retrograde ISCO\"}, AxesLabel -> {\"Spin a*\", \"Radius / M\"}, PlotStyle -> Thick, ImageSize -> 440]"]
  }],

  makeSubSection["Gravitational Deflection and Photon Capture", {
    Cell["Light rays passing a Schwarzschild black hole follow curved null geodesics. Rays with impact parameter below the critical capture threshold of about 5.196 M cross the event horizon (orange), while rays outside it are bent and escape (cyan):", "Text"],
    makeExCell["BlackHoleGeodesicPlot[1.0, ImageSize -> 440]"]
  }],

  makeSubSection["Exact Light Bending vs. Weak-Field Approximation", {
    Cell["For large impact parameters b >> M, general relativity predicts a deflection angle of approximately 4 M / b radians. Compare the exact geodesic deflection against Einstein's weak-field formula as rays approach the photon sphere:", "Text"],
    makeExCell["Module[{bs = Range[5.5, 20.0, 0.5], exactAngles}, exactAngles = Table[Module[{pts = TraceNullGeodesic[1.0, b, \"StartX\" -> 50.0, \"MaxSteps\" -> 4000], v}, v = pts[[-1]] - pts[[-2]]; Abs[ArcTan[v[[1]], v[[2]]]]], {b, bs}]; ListLinePlot[{Transpose[{bs, exactAngles}], Transpose[{bs, 4.0/bs}]}, PlotLegends -> {\"Exact GR Geodesic\", \"Einstein 4M/b\"}, AxesLabel -> {\"Impact Parameter b / M\", \"Deflection (rad)\"}, PlotStyle -> Thick, ImageSize -> 440]]"]
  }],

  makeSubSection["Frame Dragging and D-Shaped Kerr Shadows", {
    Cell["Increasing the dimensionless spin a* drags spacetime in the direction of rotation, shifting the shadow sideways, flattening its prograde edge into a D shape, and brightening the approaching side of the disk via relativistic Doppler beaming:", "Text"],
    makeExCell["GraphicsRow[Table[Labeled[BlackHoleRender[ImageSize -> {220, 124}, \"Spin\" -> a, \"Inclination\" -> 10.0, \"CameraDistance\" -> 16.0], \"a* = \" <> ToString[a], Top], {a, {0.0, 0.85, 0.98}}], ImageSize -> 600]"]
  }],

  makeSubSection["Viewing Inclination from Face-On to Edge-On", {
    Cell["Varying the observer's elevation angle above the equatorial plane shows how gravitational lensing turns a flat circular disk into a warped double-arched image as you approach an edge-on view:", "Text"],
    makeExCell["GraphicsRow[Table[Labeled[BlackHoleRender[ImageSize -> {220, 124}, \"Spin\" -> 0.9, \"Inclination\" -> inc, \"CameraDistance\" -> 17.0], ToString[inc] <> \" deg\", Top], {inc, {70, 28, 6}}], ImageSize -> 600]"]
  }],

  makeSubSection["Lensing a Custom Skybox into an Einstein Ring", {
    Cell["Turn off the accretion disk and pass any equirectangular Wolfram Language image as \"BackgroundImage\". A bright source directly behind the black hole is stretched by curved spacetime into a complete 360-degree Einstein ring:", "Text"],
    makeExCell["sky = Rasterize[Graphics[{{RGBColor[0.04, 0.06, 0.14], Rectangle[{0, 0}, {360, 180}]}, {RGBColor[0.35, 0.65, 0.95, 0.6], Table[Line[{{x, 0}, {x, 180}}], {x, 0, 360, 15}], Table[Line[{{0, y}, {360, y}}], {y, 15, 165, 15}]}, {RGBColor[0.95, 0.78, 0.35, 0.75], Line[{{0, 90}, {360, 90}}], Line[{{180, 0}, {180, 180}}]}, {RGBColor[1.0, 0.65, 0.25, 0.55], Disk[{180, 90}, 10]}, {RGBColor[1.0, 0.95, 0.8], Disk[{180, 90}, 3.5]}}, PlotRange -> {{0, 360}, {0, 180}}, PlotRangePadding -> 0, ImagePadding -> 0, AspectRatio -> 1/2], RasterSize -> {512, 256}]; BlackHoleRender[ImageSize -> {420, 236}, \"Inclination\" -> 0.0, \"AccretionDisk\" -> False, \"BackgroundImage\" -> sky]"]
  }]
};

nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "ExampleNotebook"]) :>
  Cell[CellGroupData[Prepend[exCells, h], st], opts];

Export[defNBFile, nbExpr];
Print["Patched ResourceDefinition.nb"];

(* Verify scraping and CheckPaclet *)
UsingFrontEnd[
  Needs["DefinitionNotebookClient`"];
  Needs["Wolfram`PacletCICD`"];
  Needs["DocumentationBuild`"];

  Block[{DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
    Scan[NotebookClose, Notebooks[]];
    nbo = DefinitionNotebookClient`OpenTemporaryNotebook[File[defNBFile]];
    info = DefinitionNotebookClient`ScrapeResourceInformation["Paclet", nbo, Interactive -> False];
    DefinitionNotebookClient`CloseTemporaryNotebook[nbo];
    Scan[NotebookClose, Notebooks[]];

    Print["Scraped keys: ", Keys[info]];
    Do[
      Print["  ", k, " -> ", If[k === "HeroImage", ImageDimensions[info[k]], Short[info[k], 1]]],
      {k, {"Name", "Version", "Description", "HeroImage", "MainGuidePage", "Categories", "Keywords", "LongDescription"}}
    ];

    chk = Wolfram`PacletCICD`CheckPaclet[File[defNBFile], "FailureCondition" -> None];
    Print["CheckPaclet result: ", chk];
  ];
];
