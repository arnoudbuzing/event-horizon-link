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
      "EventHorizonLink pairs a multithreaded Rust LibraryLink engine with the Wolfram Language to compute exact Kerr and Schwarzschild black hole properties, integrate equatorial null geodesics, and raytrace relativistic black holes with Doppler-beamed accretion disks.",
      "Text"
    ]
  }, st], opts];

nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "Details"]) :>
  Cell[CellGroupData[{
    h,
    Cell["Computes exact outer and inner horizons, equatorial ergosphere, prograde and retrograde photon orbits, and innermost stable circular orbits in geometric units.", "Notes"],
    Cell["Integrates null geodesics in Boyer-Lindquist coordinates using a pole-singularity-free Mino-time Hamiltonian solver for rotating spacetimes.", "Notes"],
    Cell["Renders relativistic accretion disks with gravitational redshift, Doppler beaming, secondary photon rings, and a lensed background starfield across multiple CPU cores.", "Notes"]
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
    Cell["raytracing", "Item"],
    Cell["Rust LibraryLink", "Item"]
  }, st], opts];

(* 5. ExampleNotebook: insert a real evaluated example *)
exCode1 = "Needs[\"ArnoudBuzing`EventHorizonLink`\"]";
exCode2 = "BlackHoleProperties[1.0, 0.98]";
exCode3 = "BlackHoleRender[ImageSize -> {320, 180}, \"Spin\" -> 0.98, \"Inclination\" -> 12.0, \"CameraDistance\" -> 16.0]";

makeExCell[code_String] := Module[{held, inB, outB},
  held = ToExpression[code, InputForm, HoldComplete];
  inB = Replace[held, HoldComplete[e_] :> MakeBoxes[e, StandardForm]];
  outB = ToBoxes[Quiet[ReleaseHold[held]], StandardForm];
  Cell[CellGroupData[{Cell[BoxData[inB], "Input"], Cell[BoxData[outB], "Output"]}, Open]]
];

nbExpr = nbExpr /. Cell[CellGroupData[{h_Cell, ___}, st___], opts___] /;
  (!FreeQ[{h, opts}, "ExampleNotebook"]) :>
  Cell[CellGroupData[{
    h,
    Cell["Load the paclet, inspect Kerr black hole properties, and render a spinning black hole:", "Text"],
    makeExCell[exCode1],
    makeExCell[exCode2],
    makeExCell[exCode3]
  }, st], opts];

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
