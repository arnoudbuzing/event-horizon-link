(* ::Package:: *)

(* Generates canonical source Reference and Guide documentation notebooks for ArnoudBuzing/EventHorizonLink *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

pacletName = "ArnoudBuzing/EventHorizonLink";
contextName = "ArnoudBuzing`EventHorizonLink`";
pacletShort = "EventHorizonLink";
docRoot = FileNameJoin[{Directory[], "EventHorizonLink", "Documentation", "English"}];
refDir = FileNameJoin[{docRoot, "ReferencePages", "Symbols"}];
guideDir = FileNameJoin[{docRoot, "Guides"}];
tutorialDir = FileNameJoin[{docRoot, "Tutorials"}];

If[!DirectoryQ[refDir], CreateDirectory[refDir]];
If[!DirectoryQ[guideDir], CreateDirectory[guideDir]];
If[!DirectoryQ[tutorialDir], CreateDirectory[tutorialDir]];

idCounter = 100000;
nextID[] := (idCounter += 17; idCounter);

tutorialSlug = "IntroductionToBlackHolePhysics";
tutorialTitle = "Introduction to Black Hole Physics";
tutorialURI = pacletName <> "/tutorial/" <> tutorialSlug;

(* Helper constructors for canonical InlineFormula & Links *)
sysLink[sym_String] := ButtonBox[sym, BaseStyle -> "Link"];
pacLink[sym_String] := ButtonBox[sym, BaseStyle -> "Link", ButtonData -> "paclet:" <> pacletName <> "/ref/" <> sym];
guideLink[label_String] := ButtonBox[label, BaseStyle -> "Link", ButtonData -> "paclet:" <> pacletName <> "/guide/" <> pacletShort];
tutorialLink[label_String] := ButtonBox[label, BaseStyle -> "Link", ButtonData -> "paclet:" <> tutorialURI];
ti[var_String] := StyleBox[var, "TI"];
inline[boxes_] := Cell[BoxData[boxes], "InlineFormula"];

asParts[s_String] := {s};
asParts[l_List] := l;

prependPrefix[pref_String, parts_List] :=
  If[Length[parts] > 0 && StringQ[First[parts]],
    Prepend[Rest[parts], pref <> First[parts]],
    Prepend[parts, pref]
  ];

appendSuffix[parts_List, ""] := parts;
appendSuffix[parts_List, suf_String] :=
  If[Length[parts] > 0 && StringQ[Last[parts]],
    Append[Most[parts], Last[parts] <> suf],
    Append[parts, suf]
  ];

makeUsageCell[entries_List] := Module[{n = Length[entries], parts},
  parts = Flatten[
    MapIndexed[
      Function[{e, idx},
        With[{i = First[idx]},
          Join[
            {Cell["   ", "ModInfo"], Cell[BoxData[e[[1]]], "InlineFormula"]},
            appendSuffix[
              prependPrefix[If[i == 1, " ", ""] <> "\[LineSeparator]", asParts[e[[2]]]],
              If[i < n, "\n", ""]
            ]
          ]
        ]
      ],
      entries
    ],
    1
  ];
  Cell[TextData[parts], "Usage", CellID -> nextID[]]
];

makeNoteCell[parts_] := Cell[TextData[asParts[parts]], "Notes", CellID -> nextID[]];

makeOptionTable[rows_List] := Cell[
  BoxData[
    GridBox[
      Map[
        Function[{row},
          {
            "",
            Cell[BoxData[row[[1]]], "InlineFormula"],
            Cell[BoxData[row[[2]]], "InlineFormula"],
            Cell[TextData[asParts[row[[3]]]], "TableText"]
          }
        ],
        rows
      ]
    ]
  ],
  "3ColumnTableMod",
  GridBoxOptions -> {
    GridBoxBackground -> {"Columns" -> {{None}}, "Rows" -> Table[None, {Length[rows]}]},
    GridBoxDividers -> {"Rows" -> Table[True, {Length[rows] + 1}]}
  },
  CellID -> nextID[]
];

evalExamplePair[code_String, label_Integer] := Module[{heldExpr, inBoxes, val, outBoxes},
  heldExpr = ToExpression[code, InputForm, HoldComplete];
  inBoxes = Replace[heldExpr, HoldComplete[e_] :> MakeBoxes[e, StandardForm]];
  val = Quiet[ReleaseHold[heldExpr]];
  outBoxes = ToBoxes[val, StandardForm];
  Cell[
    CellGroupData[
      {
        Cell[BoxData[inBoxes], "Input", CellLabel -> "In[" <> ToString[label] <> "]:=", CellID -> nextID[]],
        Cell[BoxData[outBoxes], "Output", CellLabel -> "Out[" <> ToString[label] <> "]=", CellID -> nextID[]]
      },
      Open
    ]
  ]
];

makeExampleCells[items_List] := Module[{blocks, buildBlock, delimCell},
  delimCell[] := Cell[
    BoxData[InterpretationBox[Cell["\t", "ExampleDelimiter"], $Line = 0; Null]],
    "ExampleDelimiter",
    CellID -> nextID[]
  ];
  buildBlock[blockItems_List] := Module[{lbl = 0},
    Flatten[
      Map[
        Function[{item},
          Switch[First[item],
            "Text", {Cell[TextData[asParts[item[[2]]]], "ExampleText", CellID -> nextID[]]},
            "Code", lbl++; {evalExamplePair[item[[2]], lbl]}
          ]
        ],
        blockItems
      ],
      1
    ]
  ];
  blocks = DeleteCases[SplitBy[items, First[#] === "Delimiter" &], {{"Delimiter"}}];
  If[Length[blocks] == 0, Return[{}]];
  Join[
    buildBlock[First[blocks]],
    Map[
      Function[{blk}, Cell[CellGroupData[Prepend[buildBlock[blk], delimCell[]], Open]]],
      Rest[blocks]
    ]
  ]
];

makeSeeAlsoCell[syms_List] := Module[{items},
  items = Riffle[
    Map[
      Function[{s},
        If[StringStartsQ[s, "sys:"],
          Cell[BoxData[sysLink[StringDrop[s, 4]]], "InlineSeeAlsoFunction"],
          Cell[BoxData[pacLink[s]], "InlineSeeAlsoFunction"]
        ]
      ],
      syms
    ],
    " \[FilledVerySmallSquare] "
  ];
  Cell[TextData[items], "SeeAlso", CellID -> nextID[]]
];

buildSymbolNotebook[spec_Association] := Module[
  {sym, uri, nb, metaCell, titleSection, usageSection, notesCells, notesSection, examplesSection, seeAlsoSection, guidesSection},
  sym = spec["Symbol"];
  uri = pacletName <> "/ref/" <> sym;

  metaCell = Cell[
    CellGroupData[
      {
        Cell["Categorization", "CategorizationSection", CellID -> nextID[]],
        Cell["Symbol", "Categorization", CellLabel -> "Entity Type", CellID -> nextID[]],
        Cell[pacletName, "Categorization", CellLabel -> "Paclet Name", CellID -> nextID[]],
        Cell[contextName, "Categorization", CellLabel -> "Context", CellID -> nextID[]],
        Cell[uri, "Categorization", CellLabel -> "URI", CellID -> nextID[]]
      },
      Closed
    ]
  ];

  usageSection = Cell[
    CellGroupData[
      {
        Cell[sym, "ObjectName", CellID -> nextID[]],
        makeUsageCell[spec["Usage"]],
        Cell[
          CellGroupData[
            Prepend[
              spec["Notes"],
              Cell["Details and Options", "NotesSection", CellID -> nextID[]]
            ],
            Open
          ]
        ]
      },
      Open
    ]
  ];

  examplesSection = Cell[
    CellGroupData[
      Join[
        {Cell["Basic Examples", "PrimaryExamplesSection", CellID -> nextID[]]},
        spec["Examples"]
      ],
      Open
    ]
  ];

  seeAlsoSection = Cell[
    CellGroupData[
      {
        Cell["See Also", "SeeAlsoSection", CellID -> nextID[]],
        makeSeeAlsoCell[spec["SeeAlso"]]
      },
      Open
    ]
  ];

  tutorialsSection = Cell[
    CellGroupData[
      {
        Cell["Tech Notes", "TechNotesSection", CellID -> nextID[]],
        Cell[TextData[tutorialLink[tutorialTitle]], "Tutorials", CellID -> nextID[]]
      },
      Open
    ]
  ];

  guidesSection = Cell[
    CellGroupData[
      {
        Cell["Related Guides", "MoreAboutSection", CellID -> nextID[]],
        Cell[TextData[guideLink["EventHorizonLink Black Hole Simulation"]], "MoreAbout", CellID -> nextID[]]
      },
      Open
    ]
  ];

  nb = Notebook[
    {
      metaCell,
      usageSection,
      examplesSection,
      seeAlsoSection,
      tutorialsSection,
      guidesSection
    },
    Saveable -> True,
    StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "FunctionPageStylesExt.nb", CharacterEncoding -> "UTF-8"],
    TaggingRules -> <|
      "InformationPopup" -> False,
      "Metadata" -> <|
        "context" -> contextName,
        "uri" -> uri,
        "type" -> "Symbol",
        "title" -> sym,
        "paclet" -> pacletName
      |>
    |>
  ];

  Export[FileNameJoin[{refDir, sym <> ".nb"}], nb];
  Print["Generated symbol page: ", sym, ".nb"];
];

(* 1. EventHorizonLibraryVersion *)
buildSymbolNotebook[<|
  "Symbol" -> "EventHorizonLibraryVersion",
  "Usage" -> {
    {
      RowBox[{"EventHorizonLibraryVersion", "[", "]"}],
      "returns the version integer of the loaded EventHorizonLink simulation engine."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Returns an integer encoding the compiled simulation engine version (for example, ", inline["100"], " for version 1.0.0)."}],
    makeNoteCell[{"Use ", inline[pacLink["EventHorizonLibraryVersion"]], " in the Wolfram Language to verify that the compiled numerical backend is loaded and ready for interactive simulations."}],
    makeNoteCell[{"If the compiled library is not available for the current ", inline[sysLink["$SystemID"]], ", a message is issued and ", inline[sysLink["$Failed"]], " is returned."}]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Load the paclet and query the active simulation engine version:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "EventHorizonLibraryVersion[]"},
      {"Delimiter"},
      {"Text", {"Verify that the native simulation library loaded cleanly and returned a positive integer:"}},
      {"Code", "IntegerQ[EventHorizonLibraryVersion[]] && EventHorizonLibraryVersion[] > 0"},
      {"Delimiter"},
      {"Text", {"Decode major and minor version components from the integer version code:"}},
      {"Code", "With[{v = EventHorizonLibraryVersion[]}, <|\"Major\" -> Quotient[v, 100], \"Minor\" -> Mod[v, 100]|>]"},
      {"Delimiter"},
      {"Text", {"Inspect the active ", inline[sysLink["$SystemID"]], " platform alongside the engine version:"}},
      {"Code", "<|\"SystemID\" -> $SystemID, \"EngineVersion\" -> EventHorizonLibraryVersion[]|>"},
      {"Delimiter"},
      {"Text", {"Guard a downstream simulation workflow by verifying the engine version before computing Kerr radii:"}},
      {"Code", "If[IntegerQ[EventHorizonLibraryVersion[]], BlackHoleProperties[1.0, 0.9][\"OuterHorizon\"], $Failed]"}
    }],
  "SeeAlso" -> {"BlackHoleProperties", "BlackHoleRender", "TraceNullGeodesic", "BlackHoleGeodesicPlot"}
|>];

(* 2. BlackHoleProperties *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleProperties",
  "Usage" -> {
    {
      RowBox[{"BlackHoleProperties", "[", ti["m"], "]"}],
      {"returns an ", inline[sysLink["Association"]], " of characteristic Schwarzschild black hole radii for mass ", inline[ti["m"]], " in geometric units."}
    },
    {
      RowBox[{"BlackHoleProperties", "[", RowBox[{ti["m"], ",", " ", ti["a"]}], "]"}],
      {"returns characteristic Kerr black hole radii for mass ", inline[ti["m"]], " and dimensionless spin ", inline[RowBox[{"-1", " ", "<=", " ", ti["a"], " ", "<=", " ", "1"}]], "."}
    },
    {
      RowBox[{"BlackHoleProperties", "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", ti["q"]}], "]"}],
      {"returns characteristic Kerr-Newman black hole radii for dimensionless spin and charge satisfying ", inline[RowBox[{SuperscriptBox[ti["a"], "2"], " ", "+", " ", SuperscriptBox[ti["q"], "2"], " ", "<=", " ", "1"}]], "."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"All quantities are expressed in geometric units (", inline[RowBox[{"G", " ", "=", " ", RowBox[{"c", " ", "=", " ", "1"}]}]], "), where mass and distance share the same units and ", inline[ti["m"]], " sets the gravitational length scale."}],
    makeNoteCell[{"In general relativity, an uncharged black hole is completely characterized by its mass ", inline[ti["m"]], " and dimensionless angular momentum ", inline[RowBox[{ti["a"], " ", "=", " ", RowBox[{"J", "/", SuperscriptBox[ti["m"], "2"]}]}]], "."}],
    makeNoteCell[{"For a non-rotating Schwarzschild black hole (", inline[RowBox[{ti["a"], " ", "=", " ", "0"}]], "), the event horizon lies at ", inline[RowBox[{"2", " ", ti["m"]}]], ", the unstable photon sphere lies at ", inline[RowBox[{"3", " ", ti["m"]}]], ", and the innermost stable circular orbit for matter lies at ", inline[RowBox[{"6", " ", ti["m"]}]], "."}],
    makeNoteCell[{"As spin increases toward the extremal Kerr limit (", inline[RowBox[{ti["a"], " ", "->", " ", "1"}]], "), frame dragging pulls the outer horizon inward toward ", inline[ti["m"]], " and allows prograde accretion disks to orbit much closer to the black hole, while pushing retrograde orbits outward toward ", inline[RowBox[{"9", " ", ti["m"]}]], "."}],
    makeNoteCell[{"Because ", inline[pacLink["BlackHoleProperties"]], " returns a standard Wolfram Language ", inline[sysLink["Association"]], ", you can immediately sweep across spin values with ", inline[sysLink["Table"]], " or plot horizon and orbit radii with ", inline[sysLink["Plot"]], "."}]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Compute characteristic radii for a unit-mass Schwarzschild black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleProperties[1.0]"},
      {"Delimiter"},
      {"Text", {"Compare with a rapidly spinning Kerr black hole (", inline[RowBox[{ti["a"], " ", "=", " ", "0.98"}]], "), where the prograde innermost stable circular orbit shrinks from 6M to 1.61M:"}},
      {"Code", "BlackHoleProperties[1.0, 0.98]"},
      {"Delimiter"},
      {"Text", {"Examine a retrograde spin (", inline[RowBox[{ti["a"], " ", "=", " ", "-0.95"}]], "), where counter-rotating stable circular orbits are pushed outward near 8.85M:"}},
      {"Code", "BlackHoleProperties[1.0, -0.95]"},
      {"Delimiter"},
      {"Text", {"Compute characteristic radii for a charged, rotating Kerr-Newman black hole (", inline[RowBox[{ti["m"], " ", "=", " ", "1.0"}]], ", ", inline[RowBox[{ti["a"], " ", "=", " ", "0.4"}]], ", ", inline[RowBox[{ti["q"], " ", "=", " ", "0.8"}]], "):"}},
      {"Code", "BlackHoleProperties[1.0, 0.4, 0.8]"},
      {"Delimiter"},
      {"Text", {"Plot how the outer horizon, prograde photon orbit, and prograde ISCO vary continuously with dimensionless spin:"}},
      {"Code", "Plot[{BlackHoleProperties[1.0, a][\"OuterHorizon\"], BlackHoleProperties[1.0, a][\"ProgradePhotonOrbit\"], BlackHoleProperties[1.0, a][\"ProgradeISCO\"]}, {a, -0.99, 0.99}, PlotLegends -> {\"OuterHorizon\", \"PhotonOrbit\", \"ISCO\"}, Frame -> True, FrameLabel -> {\"Dimensionless Spin a*\", \"Radius (M)\"}, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Compare Schwarzschild, moderate Kerr, near-extremal Kerr, and charged Kerr-Newman black holes in a ", inline[sysLink["Dataset"]], ":"}},
      {"Code", "Dataset[Table[With[{p = BlackHoleProperties[1.0, First[cfg], Last[cfg]]}, <|\"Config\" -> cfg, \"r+\" -> p[\"OuterHorizon\"], \"Photon\" -> p[\"ProgradePhotonOrbit\"], \"ISCO\" -> p[\"ProgradeISCO\"], \"bCrit\" -> p[\"CriticalImpactParameter\"]|>], {cfg, {{0.0, 0.0}, {0.7, 0.0}, {0.99, 0.0}, {0.4, 0.85}}}]]"}
    }],
  "SeeAlso" -> {"BlackHoleRender", "TraceNullGeodesic", "BlackHoleGeodesicPlot", "EventHorizonLibraryVersion"}
|>];

(* 3. TraceNullGeodesic *)
buildSymbolNotebook[<|
  "Symbol" -> "TraceNullGeodesic",
  "Usage" -> {
    {
      RowBox[{"TraceNullGeodesic", "[", RowBox[{ti["m"], ",", " ", ti["b"]}], "]"}],
      {"integrates an equatorial Schwarzschild null geodesic of mass ", inline[ti["m"]], " and impact parameter ", inline[ti["b"]], ", returning a list of ", inline[RowBox[{"{", RowBox[{ti["x"], ",", " ", ti["y"]}], "}"}]], " points."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"In general relativity, light rays follow null geodesics through curved spacetime rather than straight lines. Near a spherical mass ", inline[ti["m"]], ", spacetime curvature bends passing rays inward toward the black hole."}],
    makeNoteCell[{"The fate of an incoming light ray depends on its impact parameter ", inline[ti["b"]], " relative to the critical capture threshold ", inline[RowBox[{SubscriptBox[ti["b"], "c"], " ", "=", " ", RowBox[{"3", " ", RowBox[{sysLink["Sqrt"], "[", "3", "]"}], " ", ti["m"]}]}]], " (approximately ", inline[RowBox[{"5.196", " ", ti["m"]}]], "): rays with ", inline[RowBox[{RowBox[{sysLink["Abs"], "[", ti["b"], "]"}], " ", "<", " ", SubscriptBox[ti["b"], "c"]}]], " cross the event horizon at ", inline[RowBox[{"r", " ", "=", " ", RowBox[{"2", " ", ti["m"]}]}]], "."}],
    makeNoteCell[{"Rays with ", inline[RowBox[{RowBox[{sysLink["Abs"], "[", ti["b"], "]"}], " ", ">", " ", SubscriptBox[ti["b"], "c"]}]], " are deflected and escape; rays grazing just above ", inline[SubscriptBox[ti["b"], "c"]], " can loop around the unstable photon sphere at ", inline[RowBox[{"r", " ", "=", " ", RowBox[{"3", " ", ti["m"]}]}]], " before escaping."}],
    makeNoteCell[{"Returning raw ", inline[RowBox[{"{", RowBox[{ti["x"], ",", " ", ti["y"]}], "}"}]], " coordinate lists makes it easy to measure deflection angles, compare against Einstein's weak-field approximation ", inline[RowBox[{"4", " ", ti["m"], "/", ti["b"]}]], ", or build custom visualizations in the Wolfram Language."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"StartX\"", "30.0", {"initial horizontal distance ", inline[RowBox[{"-", ti["x"]}]], " where the incoming ray begins"}},
      {"\"MaxSteps\"", "2500", "maximum number of adaptive integration steps"},
      {"\"StepSize\"", "0.2", "base step size scaled adaptively by radial distance"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Trace a captured light ray (", inline[RowBox[{ti["b"], " ", "=", " ", "4.0"}]], ") that plunges to the event horizon and an escaping lensed ray (", inline[RowBox[{ti["b"], " ", "=", " ", "7.0"}]], "):"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "ptsCaptured = TraceNullGeodesic[1.0, 4.0]; Last[ptsCaptured]"},
      {"Code", "ptsEscaped = TraceNullGeodesic[1.0, 7.0]; Last[ptsEscaped]"},
      {"Delimiter"},
      {"Text", {"Trace a grazing photon just outside the critical impact parameter (", inline[RowBox[{ti["b"], " ", "=", " ", "5.205"}]], ") that loops around the photon sphere before escaping:"}},
      {"Code", "ptsLoop = TraceNullGeodesic[1.0, 5.205, \"MaxSteps\" -> 3500]; ListLinePlot[ptsLoop, AspectRatio -> Automatic, PlotRange -> {{-12, 12}, {-12, 12}}, ImageSize -> 300]"},
      {"Delimiter"},
      {"Text", {"Measure the outgoing deflection angle at ", inline[RowBox[{ti["b"], " ", "=", " ", "15.0"}]], " and compare against Einstein's weak-field formula ", inline[RowBox[{"4", " ", ti["m"], "/", ti["b"]}]], ":"}},
      {"Code", "With[{pts = TraceNullGeodesic[1.0, 15.0, \"StartX\" -> 60.0, \"MaxSteps\" -> 4000]}, With[{d = Last[pts] - pts[[-2]]}, <|\"MeasuredRadians\" -> -ArcTan[d[[1]], d[[2]]], \"Einstein4MOverB\" -> 4.0/15.0|>]]"},
      {"Delimiter"},
      {"Text", {"Compute the closest-approach radial distance ", inline[sysLink["Min"]], " across a sequence of impact parameters above capture:"}},
      {"Code", "Table[b -> Min[Norm /@ TraceNullGeodesic[1.0, b]], {b, Range[5.3, 9.3, 1.0]}]"},
      {"Delimiter"},
      {"Text", {"Adjust integration domain and resolution using ", inline["\"StartX\""], ", ", inline["\"StepSize\""], ", and ", inline["\"MaxSteps\""], ":"}},
      {"Code", "Length[TraceNullGeodesic[1.0, 6.0, \"StartX\" -> 20.0, \"StepSize\" -> 0.1, \"MaxSteps\" -> 2000]]"},
      {"Delimiter"},
      {"Text", {"Plot a custom family of deflected null geodesics using ", inline[sysLink["ListLinePlot"]], ":"}},
      {"Code", "ListLinePlot[Table[TraceNullGeodesic[1.0, b], {b, {5.5, 6.5, 8.0, 10.0}}], AspectRatio -> Automatic, PlotRange -> {{-20, 20}, {-14, 14}}, Epilog -> {Black, Disk[{0, 0}, 2.0]}, ImageSize -> 320]"}
    }],
  "SeeAlso" -> {"BlackHoleGeodesicPlot", "BlackHoleProperties", "BlackHoleRender"}
|>];

(* 4. BlackHoleGeodesicPlot *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleGeodesicPlot",
  "Usage" -> {
    {
      RowBox[{"BlackHoleGeodesicPlot", "[", "]"}],
      "plots a bundle of gravitationally lensed null geodesics around a unit-mass Schwarzschild black hole."
    },
    {
      RowBox[{"BlackHoleGeodesicPlot", "[", ti["m"], "]"}],
      {"plots lensed null geodesics around a Schwarzschild black hole of mass ", inline[ti["m"]], "."}
    },
    {
      RowBox[{"BlackHoleGeodesicPlot", "[", RowBox[{ti["m"], ",", " ", RowBox[{"{", RowBox[{SubscriptBox[ti["b"], "1"], ",", " ", SubscriptBox[ti["b"], "2"], ",", " ", "\[Ellipsis]"}], "}"}]}], "]"}],
      {"plots null geodesics for the specified list of impact parameters ", inline[SubscriptBox[ti["b"], ti["i"]]], "."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Visualizes how parallel incoming light rays experience progressively stronger gravitational deflection as their impact parameter approaches the critical capture radius ", inline[RowBox[{"3", " ", RowBox[{sysLink["Sqrt"], "[", "3", "]"}], " ", ti["m"]}]], "."}],
    makeNoteCell[{"Captured rays below the critical impact parameter are drawn in orange; deflected escaping rays are drawn in cyan, including strongly bent rays that swing around the photon sphere."}],
    makeNoteCell[{"The diagram overlays the black event horizon disk (", inline[RowBox[{"2", " ", ti["m"]}]], "), the dashed photon sphere circle (", inline[RowBox[{"3", " ", ti["m"]}]], "), and the dotted innermost stable circular orbit circle (", inline[RowBox[{"6", " ", ti["m"]}]], ")."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"StartX\"", "30.0", {"initial horizontal distance ", inline[RowBox[{"-", ti["x"]}]], " where incoming rays begin"}},
      {"\"MaxSteps\"", "2500", "maximum number of adaptive integration steps"},
      {"\"StepSize\"", "0.2", "base step size scaled adaptively by radial distance"},
      {sysLink["ImageSize"], "560", "width of the output plot in points"},
      {sysLink["PlotRange"], sysLink["Automatic"], "coordinate range included in the graphic"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the plot canvas"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Visualize a bundle of Schwarzschild null geodesics bending around the event horizon and photon sphere:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleGeodesicPlot[1.0, ImageSize -> 380]"},
      {"Delimiter"},
      {"Text", {"Specify a dense custom set of impact parameters bracketing the critical capture radius ", inline[RowBox[{"3", " ", RowBox[{sysLink["Sqrt"], "[", "3", "]"}]}]], " (", inline["5.196M"], "):"}},
      {"Code", "BlackHoleGeodesicPlot[1.0, {-5.5, -5.24, -5.18, -4.8, 4.8, 5.18, 5.24, 5.5}, ImageSize -> 380]"},
      {"Delimiter"},
      {"Text", {"Scale the black hole mass to ", inline[RowBox[{ti["m"], " ", "=", " ", "2.0"}]], ", doubling the event horizon, photon sphere, and capture scale:"}},
      {"Code", "BlackHoleGeodesicPlot[2.0, ImageSize -> 380]"},
      {"Delimiter"},
      {"Text", {"Zoom into the strong-field photon-sphere region using ", inline[sysLink["PlotRange"]], ":"}},
      {"Code", "BlackHoleGeodesicPlot[1.0, PlotRange -> {{-10, 10}, {-8, 8}}, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Customize the canvas with a deep navy ", inline[sysLink["Background"]], " and higher step density:"}},
      {"Code", "BlackHoleGeodesicPlot[1.0, {-7.0, -5.22, -4.5, 4.5, 5.22, 7.0}, \"StepSize\" -> 0.12, Background -> RGBColor[0.08, 0.04, 0.14], ImageSize -> 360]"}
    }],
  "SeeAlso" -> {"TraceNullGeodesic", "BlackHoleProperties", "BlackHoleRender", "sys:Graphics"}
|>];

(* 5. BlackHoleRender *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleRender",
  "Usage" -> {
    {
      RowBox[{"BlackHoleRender", "[", "]"}],
      {"renders a relativistic raytraced ", inline[sysLink["Image"]], " of a black hole surrounded by a glowing accretion disk."}
    },
    {
      RowBox[{"BlackHoleRender", "[", RowBox[{"\"Spin\"", " ", "->", " ", ti["a"]}], "]"}],
      {"renders a rotating Kerr black hole with dimensionless spin ", inline[RowBox[{"-1", " ", "<", " ", ti["a"], " ", "<", " ", "1"}]], " in Boyer-Lindquist coordinates."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Traces light rays backward from a virtual observer through curved Schwarzschild or rotating Kerr spacetime to show how gravity distorts the appearance of an accretion disk and distant starfield."}],
    makeNoteCell[{"Gravitational lensing bends light from the far side of the accretion disk over and under the black hole shadow, creating the iconic halo appearance and a crisp secondary photon ring around the shadow edge."}],
    makeNoteCell[{"Relativistic Doppler beaming brightens and blueshifts gas orbiting toward the observer while dimming and redshifting gas moving away; for rapidly spinning Kerr black holes, frame dragging shifts the shadow sideways and flattens its prograde edge into a characteristic D shape."}],
    makeNoteCell[{"Returns a native Wolfram Language ", inline[sysLink["Image"]], ", making it straightforward to explore spin, inclination, or custom skyboxes interactively with ", inline[sysLink["Manipulate"]], ", ", inline[sysLink["Table"]], ", or Wolfram image-processing functions."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {sysLink["ImageSize"], RowBox[{"{", RowBox[{"640", ",", " ", "360"}], "}"}], "output image resolution in pixels"},
      {"\"Mass\"", "1.0", "black hole mass in geometric units"},
      {"\"Spin\"", "0.0", {"dimensionless Kerr spin parameter in ", inline[RowBox[{"(", RowBox[{"-1", ",", " ", "1"}], ")"}]]}},
      {"\"Metric\"", sysLink["Automatic"], {"spacetime geometry (", inline["\"Kerr\""], " or ", inline["\"Schwarzschild\""], ")"}},
      {"\"CameraDistance\"", "18.0", "observer Boyer-Lindquist radial coordinate"},
      {"\"Inclination\"", "14.0", "observer elevation angle above the equatorial plane in degrees"},
      {"\"DiskInnerRadius\"", sysLink["Automatic"], "inner accretion disk radius (defaults to the spin-dependent innermost stable circular orbit)"},
      {"\"DiskOuterRadius\"", "16.0", "outer accretion disk radius"},
      {"\"FieldOfView\"", "45.0", "vertical camera field of view in degrees"},
      {"\"AccretionDisk\"", sysLink["True"], "whether to render the relativistic accretion disk"},
      {"\"DiskPhase\"", "0.0", "coordinate time parameter for differential Keplerian disk rotation and orbiting hot spots"},
      {"\"HotSpot\"", "0.0", "brightness of an orbiting relativistic plasma flare near the inner disk edge"},
      {"\"Jets\"", "0.0", "intensity of twin relativistic polar jets along the Kerr spin axis"},
      {"\"ObserverFrame\"", "\"Static\"", {"camera frame (", inline["\"Static\""], " or ", inline["\"FreeFall\""], ")"}},
      {"\"DiskThickness\"", "0.0", "volumetric accretion torus thickness (0 renders a razor-thin disk)"},
      {"\"RenderMode\"", "\"Realistic\"", {"output mode (", inline["\"Realistic\""], ", ", inline["\"Redshift\""], ", ", inline["\"WindingNumber\""], ", or ", inline["\"TimeDelay\""], ")"}},
      {"\"Charge\"", "0.0", "dimensionless Kerr-Newman electric charge parameter q* = Q/M"},
      {"\"Projection\"", "\"Perspective\"", {"camera projection (", inline["\"Perspective\""], " or ", inline["\"Equirectangular\""], ")"}},
      {"\"Stereo\"", sysLink["False"], {"stereoscopic 3D mode (", inline[sysLink["False"]], ", ", inline["\"Anaglyph\""], ", or ", inline["\"SideBySide\""], ")"}},
      {"\"StereoBaseline\"", "0.45", "stereoscopic eye separation in geometric units"},
      {"\"SkyMap\"", sysLink["Automatic"], {"custom 360-degree equirectangular ", inline[sysLink["Image"]], " background"}},
      {"\"BackgroundImage\"", sysLink["None"], {"optional equirectangular ", inline[sysLink["Image"]], " skybox to gravitationally lens behind the black hole"}}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Render a non-rotating Schwarzschild black hole with a lensed accretion disk:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleRender[ImageSize -> {300, 168}]"},
      {"Delimiter"},
      {"Text", {"Render a rapidly rotating Kerr black hole showing the flattened D-shaped shadow and strong Doppler beaming:"}},
      {"Code", "BlackHoleRender[ImageSize -> {300, 168}, \"Spin\" -> 0.98, \"Inclination\" -> 12.0, \"CameraDistance\" -> 16.0]"},
      {"Delimiter"},
      {"Text", {"Add twin relativistic polar jets along the Kerr spin axis using ", inline["\"Jets\""], ":"}},
      {"Code", "BlackHoleRender[ImageSize -> {300, 168}, \"Spin\" -> 0.95, \"Jets\" -> 1.8, \"Inclination\" -> 18.0]"},
      {"Delimiter"},
      {"Text", {"Switch to a thick volumetric accretion torus with ", inline["\"DiskThickness\""], " and an orbiting hot spot:"}},
      {"Code", "BlackHoleRender[ImageSize -> {300, 168}, \"Spin\" -> 0.9, \"DiskThickness\" -> 0.25, \"HotSpot\" -> 1.4, \"Inclination\" -> 10.0]"},
      {"Delimiter"},
      {"Text", {"Observe relativistic forward aberration from a radially free-falling observer frame:"}},
      {"Code", "BlackHoleRender[ImageSize -> {300, 168}, \"Spin\" -> 0.9, \"ObserverFrame\" -> \"FreeFall\", \"CameraDistance\" -> 12.0]"},
      {"Delimiter"},
      {"Text", {"Inspect false-color diagnostic ", inline["\"Redshift\""], " and photon ", inline["\"WindingNumber\""], " maps side by side:"}},
      {"Code", "GraphicsRow[{Labeled[BlackHoleRender[ImageSize -> {220, 124}, \"Spin\" -> 0.92, \"RenderMode\" -> \"Redshift\"], \"Redshift\", Top], Labeled[BlackHoleRender[ImageSize -> {220, 124}, \"Spin\" -> 0.92, \"RenderMode\" -> \"WindingNumber\"], \"WindingNumber\", Top]}, ImageSize -> 500]"},
      {"Delimiter"},
      {"Text", {"Render a charged, rotating Kerr-Newman black hole (", inline[RowBox[{ti["q"], " ", "=", " ", "0.85"}]], ") showing the contracted shadow:"}},
      {"Code", "BlackHoleRender[ImageSize -> {300, 168}, \"Spin\" -> 0.4, \"Charge\" -> 0.85, \"Inclination\" -> 16.0]"},
      {"Delimiter"},
      {"Text", {"Gravitationally lens a custom equirectangular skybox into an Einstein ring with the accretion disk disabled:"}},
      {"Code", "sky = Rasterize[Graphics[{{RGBColor[0.04, 0.06, 0.14], Rectangle[{0, 0}, {360, 180}]}, {RGBColor[0.35, 0.65, 0.95, 0.6], Table[Line[{{x, 0}, {x, 180}}], {x, 0, 360, 20}], Table[Line[{{0, y}, {360, y}}], {y, 20, 160, 20}]}, {RGBColor[1.0, 0.8, 0.35], Disk[{180, 90}, 8]}}, PlotRange -> {{0, 360}, {0, 180}}, PlotRangePadding -> 0, ImagePadding -> 0, AspectRatio -> 1/2], RasterSize -> {512, 256}]; BlackHoleRender[ImageSize -> {300, 168}, \"Inclination\" -> 0.0, \"AccretionDisk\" -> False, \"BackgroundImage\" -> sky]"}
    }],
  "SeeAlso" -> {"BlackHoleProperties", "BlackHoleGeodesicPlot", "TraceNullGeodesic", "BlackHoleOrbitPlot", "sys:Image"}
|>];

(* 6. TraceMassiveOrbit *)
buildSymbolNotebook[<|
  "Symbol" -> "TraceMassiveOrbit",
  "Usage" -> {
    {
      RowBox[{"TraceMassiveOrbit", "[", RowBox[{ti["m"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
      {"integrates an equatorial Schwarzschild timelike (massive-particle) orbit starting at ", inline[RowBox[{"{", RowBox[{SubscriptBox[ti["r"], "0"], ",", " ", "0"}], "}"}]], " with proper-time velocity ", inline[RowBox[{"{", RowBox[{SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "}"}]], ", returning a list of ", inline[RowBox[{"{", RowBox[{ti["x"], ",", " ", ti["y"]}], "}"}]], " points."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Massive particles in Schwarzschild spacetime obey the general-relativistic radial equation with an extra attractive ", inline[RowBox[{"-", "3", " ", ti["m"], " ", SuperscriptBox[ti["h"], "2"], "/", SuperscriptBox[ti["r"], "4"]}]], " term beyond Newtonian gravity."}],
    makeNoteCell[{"This general-relativistic correction produces perihelion precession, zoom-whirl orbits near the unstable circular orbit barrier, and plunges across the event horizon inside the innermost stable circular orbit at ", inline[RowBox[{"6", " ", ti["m"]}]], "."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"MaxSteps\"", "4000", "maximum number of adaptive integration steps"},
      {"\"StepSize\"", "0.2", "base proper-time step size scaled adaptively by radial distance"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Trace a relativistic precessing orbit and check its point array dimensions:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "pts = TraceMassiveOrbit[1.0, 18.0, 0.0, 0.2335, \"MaxSteps\" -> 2000]; Dimensions[pts]"},
      {"Delimiter"},
      {"Text", {"Verify radial conservation for an exact circular orbit at ", inline[RowBox[{ti["r"], " ", "=", " ", RowBox[{"10", " ", ti["m"]}]}]], " with ", inline[RowBox[{SubscriptBox[ti["v"], "\[Phi]"], " ", "=", " ", RowBox[{"1", "/", RowBox[{sysLink["Sqrt"], "[", "7", "]"}]}]}]], ":"}},
      {"Code", "MinMax[Norm /@ TraceMassiveOrbit[1.0, 10.0, 0.0, 1.0/Sqrt[7.0], \"MaxSteps\" -> 1200]]"},
      {"Delimiter"},
      {"Text", {"Integrate a low-angular-momentum plunging orbit and verify capture near the ", inline["2M"], " event horizon:"}},
      {"Code", "Norm[Last[TraceMassiveOrbit[1.0, 12.0, 0.0, 0.20, \"MaxSteps\" -> 1500]]]"},
      {"Delimiter"},
      {"Text", {"Plot the radial distance ", inline[RowBox[{"r", "(", ti["n"], ")"}]], " across integration steps for a perihelion-precessing orbit:"}},
      {"Code", "ListLinePlot[Norm /@ TraceMassiveOrbit[1.0, 14.0, 0.0, 0.295, \"MaxSteps\" -> 1500], Frame -> True, FrameLabel -> {\"Step\", \"r / M\"}, ImageSize -> 320]"},
      {"Delimiter"},
      {"Text", {"Control integration fineness with ", inline["\"StepSize\""], " and compare total sample counts:"}},
      {"Code", "{Length[TraceMassiveOrbit[1.0, 14.0, 0.0, 0.295, \"MaxSteps\" -> 1000, \"StepSize\" -> 0.1]], Length[TraceMassiveOrbit[1.0, 14.0, 0.0, 0.295, \"MaxSteps\" -> 1000, \"StepSize\" -> 0.3]]}"}
    }],
  "SeeAlso" -> {"BlackHoleOrbitPlot", "TraceNullGeodesic", "BlackHoleProperties", "BlackHoleRender"}
|>];

(* 7. BlackHoleOrbitPlot *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleOrbitPlot",
  "Usage" -> {
    {
      RowBox[{"BlackHoleOrbitPlot", "[", RowBox[{ti["m"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
      {"plots a relativistic massive-particle orbit around a Schwarzschild black hole of mass ", inline[ti["m"]], "."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Overlays the trajectory from ", inline[pacLink["TraceMassiveOrbit"]], " with the event horizon disk (", inline[RowBox[{"2", " ", ti["m"]}]], "), the dashed photon sphere (", inline[RowBox[{"3", " ", ti["m"]}]], "), and the dotted innermost stable circular orbit (", inline[RowBox[{"6", " ", ti["m"]}]], ")."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"MaxSteps\"", "4000", "maximum number of adaptive integration steps"},
      {"\"StepSize\"", "0.2", "base proper-time step size scaled adaptively by radial distance"},
      {sysLink["ImageSize"], "560", "width of the output plot in points"},
      {sysLink["PlotRange"], sysLink["Automatic"], "coordinate range included in the graphic"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the plot canvas"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Plot a relativistic zoom-whirl orbit around a unit-mass Schwarzschild black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleOrbitPlot[1.0, 18.0, 0.0, 0.2335, \"MaxSteps\" -> 3000, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Visualize classic general-relativistic perihelion precession forming a multi-lobed rosette:"}},
      {"Code", "BlackHoleOrbitPlot[1.0, 14.0, 0.0, 0.295, \"MaxSteps\" -> 3000, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Plot a plunging trajectory spiraling inside the ISCO and falling across the horizon:"}},
      {"Code", "BlackHoleOrbitPlot[1.0, 12.0, 0.0, 0.20, \"MaxSteps\" -> 1500, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Plot a stable circular orbit at ", inline[RowBox[{ti["r"], " ", "=", " ", RowBox[{"10", " ", ti["m"]}]}]], " outside the dotted 6M ISCO:"}},
      {"Code", "BlackHoleOrbitPlot[1.0, 10.0, 0.0, 1.0/Sqrt[7.0], \"MaxSteps\" -> 1200, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Zoom into the inner strong-field region around the ISCO with ", inline[sysLink["PlotRange"]], " and a custom background:"}},
      {"Code", "BlackHoleOrbitPlot[1.0, 18.0, 0.0, 0.2335, \"MaxSteps\" -> 2000, PlotRange -> {{-12, 12}, {-12, 12}}, Background -> RGBColor[0.08, 0.05, 0.12], ImageSize -> 360]"}
    }],
  "SeeAlso" -> {"TraceMassiveOrbit", "BlackHoleGeodesicPlot", "BlackHoleProperties", "BlackHoleOrbitPlot3D", "sys:Graphics"}
|>];

(* 8. BlackHoleShadowCurve *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleShadowCurve",
  "Usage" -> {
    {
      RowBox[{"BlackHoleShadowCurve", "[", RowBox[{ti["m"], ",", " ", ti["a"]}], "]"}],
      {"returns Bardeen's exact analytical Kerr black hole shadow contour ", inline[RowBox[{"{", RowBox[{"\[Alpha]", ",", " ", "\[Beta]"}], "}"}]], " for an equatorial observer."}
    },
    {
      RowBox[{"BlackHoleShadowCurve", "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", ti["inc"]}], "]"}],
      {"computes the shadow contour for an observer at inclination ", inline[ti["inc"]], " degrees above the equatorial plane."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Evaluates the exact parametric critical curve of unstable spherical photon orbits in Kerr spacetime."}],
    makeNoteCell[{"For ", inline[RowBox[{ti["a"], " ", "=", " ", "0"}]], ", the contour is a circle of radius ", inline[RowBox[{"3", " ", RowBox[{sysLink["Sqrt"], "[", "3", "]"}], " ", ti["m"]}]], "; as ", inline[RowBox[{ti["a"], " ", "->", " ", "1"}]], ", the shadow shifts sideways and flattens on the prograde side into a D shape."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Samples\"", "200", "number of boundary sample points evaluated around the shadow contour"},
      {"\"Charge\"", "0.0", "dimensionless Kerr-Newman electric charge parameter q* = Q/M"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Plot the analytical Kerr shadow boundary for ", inline[RowBox[{ti["a"], " ", "=", " ", "0.98"}]], ":"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "ListLinePlot[BlackHoleShadowCurve[1.0, 0.98, 0.0], AspectRatio -> Automatic, ImageSize -> 300]"},
      {"Delimiter"},
      {"Text", {"Overlay equatorial black hole shadows across spins 0.0, 0.7, and 0.99 to observe frame-dragging displacement and flattening:"}},
      {"Code", "ListLinePlot[Table[BlackHoleShadowCurve[1.0, a, 0.0], {a, {0.0, 0.7, 0.99}}], PlotLegends -> {\"a* = 0\", \"a* = 0.7\", \"a* = 0.99\"}, AspectRatio -> Automatic, Frame -> True, FrameLabel -> {\"\[Alpha] / M\", \"\[Beta] / M\"}, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Show how the Kerr shadow symmetrizes as observer inclination increases from the equator (", inline["0\[Degree]"], ") toward the pole (" , inline["75\[Degree]"], "):"}},
      {"Code", "ListLinePlot[Table[BlackHoleShadowCurve[1.0, 0.99, inc], {inc, {0.0, 35.0, 75.0}}], PlotLegends -> {\"0\[Degree]\", \"35\[Degree]\", \"75\[Degree]\"}, AspectRatio -> Automatic, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Demonstrate how increasing electric ", inline["\"Charge\""], " contracts the Kerr-Newman black hole shadow:"}},
      {"Code", "ListLinePlot[Table[BlackHoleShadowCurve[1.0, 0.2, 0.0, \"Charge\" -> q], {q, {0.0, 0.7, 0.95}}], PlotLegends -> {\"q* = 0\", \"q* = 0.7\", \"q* = 0.95\"}, AspectRatio -> Automatic, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Measure horizontal centroid shift and width-to-height ratio of a near-extremal shadow:"}},
      {"Code", "With[{pts = BlackHoleShadowCurve[1.0, 0.99, 0.0]}, <|\"CentroidAlpha\" -> Mean[pts[[All, 1]]], \"Width\" -> -Subtract @@ MinMax[pts[[All, 1]]], \"Height\" -> -Subtract @@ MinMax[pts[[All, 2]]]|>]"}
    }],
  "SeeAlso" -> {"BlackHoleRender", "BlackHoleProperties", "BinaryBlackHoleRender"}
|>];

(* 9. TraceKerrOrbit *)
buildSymbolNotebook[<|
  "Symbol" -> "TraceKerrOrbit",
  "Usage" -> {
    {
      RowBox[{"TraceKerrOrbit", "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["\[Theta]"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Theta]"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
      {"integrates an exact 3D Kerr timelike geodesic and returns a list of ", inline[RowBox[{"{", RowBox[{ti["x"], ",", " ", ti["y"], ",", " ", ti["z"]}], "}"}]], " coordinates."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Integrates the singularity-free Mino-time Hamiltonian equations for a massive test particle in rotating Kerr spacetime, reproducing Lense-Thirring nodal precession of inclined orbits."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"MaxSteps\"", "4000", "maximum number of Mino-time integration steps"},
      {"\"StepSize\"", "0.25", "Mino-time integration step size"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Integrate a 3D inclined orbit around a spinning Kerr black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "Dimensions[TraceKerrOrbit[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1000]]"},
      {"Delimiter"},
      {"Text", {"Compare prograde (", inline["0.95"], ") and retrograde (", inline["-0.95"], ") orbital radial bounds for identical initial conditions:"}},
      {"Code", "Table[a -> MinMax[Norm /@ TraceKerrOrbit[1.0, a, 12.0, 1.0, 0.0, 0.12, 0.28, \"MaxSteps\" -> 1200]], {a, {0.95, -0.95}}]"},
      {"Delimiter"},
      {"Text", {"Plot radial oscillation over integration steps:"}},
      {"Code", "ListLinePlot[Norm /@ TraceKerrOrbit[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1200], Frame -> True, FrameLabel -> {\"Step\", \"r / M\"}, ImageSize -> 320]"},
      {"Delimiter"},
      {"Text", {"Plot the vertical ", inline[ti["z"]], "-coordinate oscillation across the equatorial plane:"}},
      {"Code", "ListLinePlot[TraceKerrOrbit[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1200][[All, 3]], Frame -> True, FrameLabel -> {\"Step\", \"z / M\"}, ImageSize -> 320]"},
      {"Delimiter"},
      {"Text", {"Render the raw 3D coordinate trajectory with ", inline[sysLink["Graphics3D"]], ":"}},
      {"Code", "Graphics3D[{Orange, Line[TraceKerrOrbit[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1200]]}, Boxed -> False, ImageSize -> 300]"}
    }],
  "SeeAlso" -> {"BlackHoleOrbitPlot3D", "TraceMassiveOrbit", "BlackHoleProperties"}
|>];

(* 10. BlackHoleOrbitPlot3D *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleOrbitPlot3D",
  "Usage" -> {
    {
      RowBox[{"BlackHoleOrbitPlot3D", "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["\[Theta]"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Theta]"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
      "renders a 3D visualization of a precessing Kerr massive-particle orbit together with the event horizon and translucent oblate ergosphere."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Combines the 3D geodesic trajectory from ", inline[pacLink["TraceKerrOrbit"]], " with the outer Kerr event horizon sphere and the oblate ergosphere boundary ", inline[RowBox[{SubscriptBox[ti["r"], "e"], "(", ti["\[Theta]"], ")"}]], "."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"MaxSteps\"", "4000", "maximum number of Mino-time integration steps"},
      {"\"StepSize\"", "0.25", "Mino-time integration step size"},
      {sysLink["ImageSize"], "560", "width of the output 3D plot in points"},
      {sysLink["ViewPoint"], RowBox[{"{", RowBox[{"2.1", ",", " ", "-1.8", ",", " ", "1.1"}], "}"}], "3D camera viewing position"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the 3D scene"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Visualize Lense-Thirring precession around a rapidly rotating Kerr black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleOrbitPlot3D[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1500, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Compare a non-rotating Schwarzschild orbit against a frame-dragged Kerr orbit side by side:"}},
      {"Code", "GraphicsRow[{Labeled[BlackHoleOrbitPlot3D[1.0, 0.0, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1200, ImageSize -> 240], \"a* = 0.0\", Top], Labeled[BlackHoleOrbitPlot3D[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1200, ImageSize -> 240], \"a* = 0.95\", Top]}, ImageSize -> 520]"},
      {"Delimiter"},
      {"Text", {"Visualize a retrograde inclined orbit around a counter-rotating black hole (", inline[RowBox[{ti["a"], " ", "=", " ", "-0.90"}]], "):"}},
      {"Code", "BlackHoleOrbitPlot3D[1.0, -0.90, 12.0, 1.0, 0.0, 0.12, 0.28, \"MaxSteps\" -> 1400, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Inspect nodal precession from directly above the spin axis using ", inline[sysLink["ViewPoint"]], ":"}},
      {"Code", "BlackHoleOrbitPlot3D[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1500, ViewPoint -> {0, 0, 3.5}, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"View the inclined orbital plane edge-on with a black background:"}},
      {"Code", "BlackHoleOrbitPlot3D[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1400, ViewPoint -> {0, -3.5, 0.2}, Background -> Black, ImageSize -> 340]"}
    }],
  "SeeAlso" -> {"TraceKerrOrbit", "BlackHoleOrbitPlot", "BlackHoleProperties"}
|>];

(* 11. BinaryBlackHoleRender *)
buildSymbolNotebook[<|
  "Symbol" -> "BinaryBlackHoleRender",
  "Usage" -> {
    {
      RowBox[{"BinaryBlackHoleRender", "[", "]"}],
      {"renders a relativistic raytraced ", inline[sysLink["Image"]], " of an orbiting Majumdar-Papapetrou binary black hole system."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Integrates exact 3D null geodesics in the Majumdar-Papapetrou two-black-hole metric, displaying twin primary shadows, eyebrow-shaped secondary shadows, and an optional circumbinary accretion disk."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {sysLink["ImageSize"], RowBox[{"{", RowBox[{"640", ",", " ", "360"}], "}"}], "output image resolution in pixels"},
      {"\"Mass1\"", "1.0", "mass of the first black hole"},
      {"\"Mass2\"", "1.0", "mass of the second black hole"},
      {"\"Separation\"", "4.5", "coordinate separation between the two black holes"},
      {"\"OrbitalPhase\"", "0.0", "orbital azimuth angle in radians"},
      {"\"CameraDistance\"", "18.0", "observer distance from the center of mass"},
      {"\"Inclination\"", "12.0", "observer elevation angle above the orbital plane in degrees"},
      {"\"FieldOfView\"", "45.0", "vertical camera field of view in degrees"},
      {"\"AccretionDisk\"", sysLink["True"], "whether to render the circumbinary accretion disk"},
      {"\"BackgroundImage\"", sysLink["None"], {"optional equirectangular ", inline[sysLink["Image"]], " skybox"}}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Render an orbiting binary black hole pair with a circumbinary accretion disk:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BinaryBlackHoleRender[ImageSize -> {300, 168}, \"Separation\" -> 4.6]"},
      {"Delimiter"},
      {"Text", {"Disable the accretion disk and view near the orbital plane to highlight secondary eyebrow shadows:"}},
      {"Code", "BinaryBlackHoleRender[ImageSize -> {300, 168}, \"AccretionDisk\" -> False, \"Inclination\" -> 2.0, \"Separation\" -> 4.2]"},
      {"Delimiter"},
      {"Text", {"Render an unequal-mass binary black hole pair with ", inline["\"Mass1\""], " = 1.4 and ", inline["\"Mass2\""], " = 0.6:"}},
      {"Code", "BinaryBlackHoleRender[ImageSize -> {300, 168}, \"Mass1\" -> 1.4, \"Mass2\" -> 0.6, \"Separation\" -> 4.8]"},
      {"Delimiter"},
      {"Text", {"Sample three orbital phases across an orbit using ", inline["\"OrbitalPhase\""], ":"}},
      {"Code", "GraphicsRow[Table[BinaryBlackHoleRender[ImageSize -> {200, 112}, \"OrbitalPhase\" -> ph], {ph, {0.0, 0.8, 1.6}}], ImageSize -> 540]"},
      {"Delimiter"},
      {"Text", {"Compare a tight binary (", inline["\"Separation\" -> 3.0"], ") against a wider pair (", inline["\"Separation\" -> 6.0"], "):"}},
      {"Code", "GraphicsRow[{BinaryBlackHoleRender[ImageSize -> {240, 135}, \"Separation\" -> 3.0], BinaryBlackHoleRender[ImageSize -> {240, 135}, \"Separation\" -> 6.0]}, ImageSize -> 520]"},
      {"Delimiter"},
      {"Text", {"View the circumbinary accretion disk from a steeper camera ", inline["\"Inclination\""], " of 45 degrees:"}},
      {"Code", "BinaryBlackHoleRender[ImageSize -> {300, 168}, \"Inclination\" -> 45.0, \"CameraDistance\" -> 22.0]"}
    }],
  "SeeAlso" -> {"BlackHoleRender", "BlackHoleShadowCurve", "BlackHoleProperties"}
|>];

(* 12. WormholeRender *)
buildSymbolNotebook[<|
  "Symbol" -> "WormholeRender",
  "Usage" -> {
    {
      RowBox[{"WormholeRender", "[", "]"}],
      {"renders a relativistic raytraced ", inline[sysLink["Image"]], " of a traversable Morris-Thorne wormhole connecting two distinct universes."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Integrates exact null geodesics through an Ellis / Morris-Thorne traversable wormhole throat connecting Universe A (l > 0) and Universe B (l < 0)."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {sysLink["ImageSize"], RowBox[{"{", RowBox[{"640", ",", " ", "360"}], "}"}], "output image resolution in pixels"},
      {"\"ThroatRadius\"", "1.5", "wormhole throat radius b0"},
      {"\"CameraPosition\"", "8.0", "proper radial coordinate l of the observer (positive in Universe A, negative in Universe B)"},
      {"\"Yaw\"", "0.0", "horizontal camera look angle in degrees"},
      {"\"Pitch\"", "0.0", "vertical camera look angle in degrees"},
      {"\"FieldOfView\"", "55.0", "vertical camera field of view in degrees"},
      {"\"Projection\"", "\"Perspective\"", {"camera projection (", inline["\"Perspective\""], " or ", inline["\"Equirectangular\""], ")"}},
      {"\"BackgroundImageA\"", sysLink["None"], {"optional equirectangular ", inline[sysLink["Image"]], " skybox for Universe A"}},
      {"\"BackgroundImageB\"", sysLink["None"], {"optional equirectangular ", inline[sysLink["Image"]], " skybox for Universe B"}}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Look through the traversable wormhole throat into Universe B from ", inline[RowBox[{ti["l"], " ", "=", " ", "6.0"}]], ":"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "WormholeRender[ImageSize -> {300, 168}, \"CameraPosition\" -> 6.0]"},
      {"Delimiter"},
      {"Text", {"Stand right on the wormhole throat (", inline[RowBox[{ti["l"], " ", "=", " ", "0.0"}]], "), where each hemisphere looks into a different universe:"}},
      {"Code", "WormholeRender[ImageSize -> {300, 168}, \"CameraPosition\" -> 0.0]"},
      {"Delimiter"},
      {"Text", {"Cross into Universe B (", inline[RowBox[{ti["l"], " ", "=", " ", "-6.0"}]], ") and look back through the throat toward Universe A:"}},
      {"Code", "WormholeRender[ImageSize -> {300, 168}, \"CameraPosition\" -> -6.0]"},
      {"Delimiter"},
      {"Text", {"Visualize a flythrough sequence traversing the wormhole from ", inline[RowBox[{ti["l"], " ", "=", " ", "6.0"}]], " to ", inline[RowBox[{ti["l"], " ", "=", " ", "-4.0"}]], ":"}},
      {"Code", "GraphicsRow[Table[WormholeRender[ImageSize -> {200, 112}, \"CameraPosition\" -> l], {l, {6.0, 1.5, -4.0}}], ImageSize -> 540]"},
      {"Delimiter"},
      {"Text", {"Widen the ", inline["\"ThroatRadius\""], " and pan the camera off-axis with ", inline["\"Yaw\""], ":"}},
      {"Code", "WormholeRender[ImageSize -> {300, 168}, \"ThroatRadius\" -> 2.4, \"CameraPosition\" -> 6.5, \"Yaw\" -> 18.0]"},
      {"Delimiter"},
      {"Text", {"Render a full 360-degree equirectangular panorama from inside the throat entrance:"}},
      {"Code", "WormholeRender[ImageSize -> {320, 160}, \"CameraPosition\" -> 3.0, \"Projection\" -> \"Equirectangular\"]"}
    }],
  "SeeAlso" -> {"BlackHoleRender", "BinaryBlackHoleRender", "sys:Image"}
|>];

(* 13. BlackHolePolarizationPlot *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHolePolarizationPlot",
  "Usage" -> {
    {
      RowBox[{"BlackHolePolarizationPlot", "[", "]"}],
      {"renders an Event Horizon Telescope style polarized synchrotron intensity and EVPA swirl map in Kerr spacetime."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Parallel-transports synchrotron polarization vectors from an equatorial magnetized accretion disk to a distant observer using the exact Walker-Penrose constant along Kerr null geodesics."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {sysLink["ImageSize"], RowBox[{"{", RowBox[{"560", ",", " ", "560"}], "}"}], "output graphic dimensions in points"},
      {"\"Mass\"", "1.0", "black hole mass in geometric units"},
      {"\"Spin\"", "0.90", "dimensionless Kerr spin parameter"},
      {"\"CameraDistance\"", "26.0", "observer Boyer-Lindquist radial coordinate"},
      {"\"Inclination\"", "70.0", "observer elevation angle above the equatorial plane in degrees"},
      {"\"DiskInnerRadius\"", sysLink["Automatic"], "inner accretion disk radius (defaults to the spin-dependent innermost stable circular orbit)"},
      {"\"DiskOuterRadius\"", "14.0", "outer accretion disk radius"},
      {"\"FieldOfView\"", "58.0", "vertical camera field of view in degrees"},
      {"\"MagneticField\"", "\"Helical\"", {"fluid-frame magnetic field geometry (", inline["\"Toroidal\""], ", ", inline["\"Radial\""], ", ", inline["\"Vertical\""], ", or ", inline["\"Helical\""], ")"}},
      {"\"Resolution\"", RowBox[{"{", RowBox[{"220", ",", " ", "220"}], "}"}], "raytracing grid resolution in pixels"},
      {"\"TickGrid\"", "22", "number of electric vector position angle (EVPA) ticks sampled per axis"},
      {"\"BlurRadius\"", "1.5", "Gaussian VLBI beam smoothing radius in pixels"},
      {"\"ReturnStokes\"", sysLink["False"], "if True, returns raw Stokes I, Q, U arrays instead of a rendered graphic"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Visualize EHT-style polarization swirl ticks for a helical magnetic field:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHolePolarizationPlot[ImageSize -> 320, \"Resolution\" -> {130, 130}, \"MagneticField\" -> \"Helical\"]"},
      {"Delimiter"},
      {"Text", {"Compare all four fluid-frame magnetic field geometries in a grid:"}},
      {"Code", "GraphicsGrid[Partition[Table[Labeled[BlackHolePolarizationPlot[\"MagneticField\" -> f, \"Resolution\" -> {90, 90}, \"TickGrid\" -> 14, ImageSize -> 180], f, Top], {f, {\"Toroidal\", \"Radial\", \"Vertical\", \"Helical\"}}], 2], ImageSize -> 420]"},
      {"Delimiter"},
      {"Text", {"Compare polarization structure for non-rotating Schwarzschild vs rapidly spinning Kerr spacetimes:"}},
      {"Code", "GraphicsRow[{Labeled[BlackHolePolarizationPlot[\"Spin\" -> 0.0, \"Resolution\" -> {110, 110}, ImageSize -> 220], \"a* = 0.0\", Top], Labeled[BlackHolePolarizationPlot[\"Spin\" -> 0.95, \"Resolution\" -> {110, 110}, ImageSize -> 220], \"a* = 0.95\", Top]}, ImageSize -> 480]"},
      {"Delimiter"},
      {"Text", {"Compare nearly face-on (", inline["75\[Degree]"], ") and strongly inclined (", inline["25\[Degree]"], ") observer orientations:"}},
      {"Code", "GraphicsRow[{Labeled[BlackHolePolarizationPlot[\"Inclination\" -> 75.0, \"Resolution\" -> {110, 110}, ImageSize -> 220], \"75\[Degree]\", Top], Labeled[BlackHolePolarizationPlot[\"Inclination\" -> 25.0, \"Resolution\" -> {110, 110}, ImageSize -> 220], \"25\[Degree]\", Top]}, ImageSize -> 480]"},
      {"Delimiter"},
      {"Text", {"Simulate sharper versus coarser VLBI telescope beam resolution by varying ", inline["\"BlurRadius\""], ":"}},
      {"Code", "GraphicsRow[{BlackHolePolarizationPlot[\"BlurRadius\" -> 0.5, \"Resolution\" -> {110, 110}, ImageSize -> 220], BlackHolePolarizationPlot[\"BlurRadius\" -> 3.0, \"Resolution\" -> {110, 110}, ImageSize -> 220]}, ImageSize -> 480]"},
      {"Delimiter"},
      {"Text", {"Return raw Stokes I, Q, U arrays with ", inline["\"ReturnStokes\" -> True"], " to compute the peak linear polarization amplitude:"}},
      {"Code", "With[{s = BlackHolePolarizationPlot[\"ReturnStokes\" -> True, \"Resolution\" -> {80, 80}]}, <|\"Keys\" -> Keys[s], \"MaxLinearP\" -> Max[Sqrt[s[\"Q\"]^2 + s[\"U\"]^2]]|>]"}
    }],
  "SeeAlso" -> {"BlackHoleRender", "BlackHoleSpectrumPlot", "BlackHoleProperties"}
|>];

(* 14. BlackHoleSpectrum *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleSpectrum",
  "Usage" -> {
    {
      RowBox[{"BlackHoleSpectrum", "[", RowBox[{ti["a"], ",", " ", ti["inc"]}], "]"}],
      {"computes a relativistically broadened accretion disk emission line profile ", inline[RowBox[{"{", RowBox[{ti["energyKeV"], ",", " ", ti["flux"]}], "}"}]], "."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Integrates exact gravitational redshift and Doppler beaming factors across a Kerr or Kerr-Newman accretion disk to produce broadened fluorescent iron K-alpha line profiles."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Mass\"", "1.0", "black hole mass in geometric units"},
      {"\"Charge\"", "0.0", "dimensionless Kerr-Newman electric charge parameter q* = Q/M"},
      {"\"DiskInnerRadius\"", sysLink["Automatic"], "inner accretion disk radius (defaults to the spin-dependent innermost stable circular orbit)"},
      {"\"DiskOuterRadius\"", "20.0", "outer accretion disk radius"},
      {"\"EmissivityIndex\"", "3.0", {"radial disk surface emissivity power-law index ", inline[ti["q"]]}},
      {"\"RestEnergy\"", "6.4", "rest-frame emission line energy in keV"},
      {"\"EnergyRange\"", RowBox[{"{", RowBox[{"0.15", ",", " ", "1.35"}], "}"}], "fractional observed energy range relative to the rest energy"},
      {"\"Bins\"", "160", "number of energy bins in the output spectrum"},
      {"\"Resolution\"", "220", "image-plane raytracing grid resolution per axis"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Compute a 100-bin relativistically broadened line profile for ", inline["a* = 0.98"], " at ", inline["35\[Degree]"], ":"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "Dimensions[BlackHoleSpectrum[0.98, 35.0, \"Bins\" -> 100, \"Resolution\" -> 120]]"},
      {"Delimiter"},
      {"Text", {"Compare total relativistic red-wing flux below 4.0 keV for Schwarzschild versus rapidly spinning Kerr:"}},
      {"Code", "Table[a -> Total[Select[BlackHoleSpectrum[a, 35.0, \"Bins\" -> 100, \"Resolution\" -> 110], First[#] < 4.0 &][[All, 2]]], {a, {0.0, 0.98}}]"},
      {"Delimiter"},
      {"Text", {"Find the peak observed photon energy in keV as inclination varies from ", inline["15\[Degree]"], " to ", inline["75\[Degree]"], ":"}},
      {"Code", "Table[inc -> MaximalBy[BlackHoleSpectrum[0.9, inc, \"Bins\" -> 100, \"Resolution\" -> 110], Last][[1, 1]], {inc, {15.0, 45.0, 75.0}}]"},
      {"Delimiter"},
      {"Text", {"Compare shallow (", inline["2.0"], ") and steep (", inline["4.5"], ") disk emissivity profiles using ", inline[sysLink["ListLinePlot"]], ":"}},
      {"Code", "ListLinePlot[Table[BlackHoleSpectrum[0.95, 35.0, \"EmissivityIndex\" -> q, \"Resolution\" -> 110], {q, {2.0, 4.5}}], PlotLegends -> {\"q = 2.0\", \"q = 4.5\"}, Frame -> True, FrameLabel -> {\"Energy (keV)\", \"Flux\"}, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Compute a line profile for a charged Kerr-Newman black hole with ", inline["\"Charge\" -> 0.7"], ":"}},
      {"Code", "ListLinePlot[BlackHoleSpectrum[0.5, 35.0, \"Charge\" -> 0.7, \"Resolution\" -> 110], Frame -> True, FrameLabel -> {\"Energy (keV)\", \"Flux\"}, ImageSize -> 340]"}
    }],
  "SeeAlso" -> {"BlackHoleSpectrumPlot", "BlackHoleRender", "BlackHoleProperties"}
|>];

(* 15. BlackHoleSpectrumPlot *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleSpectrumPlot",
  "Usage" -> {
    {
      RowBox[{"BlackHoleSpectrumPlot", "[", RowBox[{ti["a"], ",", " ", ti["inc"]}], "]"}],
      "plots a relativistically broadened 6.4 keV Fe K-alpha X-ray emission line profile."
    },
    {
      RowBox[{"BlackHoleSpectrumPlot", "[", RowBox[{RowBox[{"{", RowBox[{SubscriptBox[ti["a"], "1"], ",", " ", SubscriptBox[ti["a"], "2"], ",", " ", "\[Ellipsis]"}], "}"}], ",", " ", ti["inc"]}], "]"}],
      "overlays broadened emission line profiles across multiple dimensionless black hole spins."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Higher spin brings the inner stable orbit closer to the event horizon, creating a prominent low-energy redshifted tail below 6.4 keV."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Mass\"", "1.0", "black hole mass in geometric units"},
      {"\"Charge\"", "0.0", "dimensionless Kerr-Newman electric charge parameter q* = Q/M"},
      {"\"DiskInnerRadius\"", sysLink["Automatic"], "inner accretion disk radius (defaults to the spin-dependent innermost stable circular orbit)"},
      {"\"DiskOuterRadius\"", "20.0", "outer accretion disk radius"},
      {"\"EmissivityIndex\"", "3.0", {"radial disk surface emissivity power-law index ", inline[ti["q"]]}},
      {"\"RestEnergy\"", "6.4", "rest-frame emission line energy in keV"},
      {"\"EnergyRange\"", RowBox[{"{", RowBox[{"0.15", ",", " ", "1.35"}], "}"}], "fractional observed energy range relative to the rest energy"},
      {"\"Bins\"", "160", "number of energy bins in the plotted spectrum"},
      {"\"Resolution\"", "220", "image-plane raytracing grid resolution per axis"},
      {sysLink["ImageSize"], "560", "width of the output plot in points"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the plot canvas"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Overlay 6.4 keV Fe K-alpha line profiles for Schwarzschild (0.0) and rapidly spinning Kerr (0.98) black holes:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleSpectrumPlot[{0.0, 0.98}, 35.0, \"Resolution\" -> 110, ImageSize -> 380]"},
      {"Delimiter"},
      {"Text", {"Plot a single emission line profile for a rapidly spinning black hole (" , inline["a* = 0.95"], "):"}},
      {"Code", "BlackHoleSpectrumPlot[0.95, 30.0, \"Resolution\" -> 110, ImageSize -> 380]"},
      {"Delimiter"},
      {"Text", {"Overlay four spins from 0.0 to 0.99 to trace the systematic growth of the gravitational red wing:"}},
      {"Code", "BlackHoleSpectrumPlot[{0.0, 0.5, 0.85, 0.99}, 40.0, \"Resolution\" -> 100, ImageSize -> 380]"},
      {"Delimiter"},
      {"Text", {"Compare a nearly face-on disk (", inline["20\[Degree]"], ") against an edge-on Doppler-split disk (", inline["65\[Degree]"], ") side by side:"}},
      {"Code", "GraphicsRow[{BlackHoleSpectrumPlot[0.9, 20.0, \"Resolution\" -> 100, ImageSize -> 240], BlackHoleSpectrumPlot[0.9, 65.0, \"Resolution\" -> 100, ImageSize -> 240]}, ImageSize -> 520]"},
      {"Delimiter"},
      {"Text", {"Customize the line ", inline["\"RestEnergy\""], " for ionized Fe XXV (6.7 keV) and increase disk emissivity steepness:"}},
      {"Code", "BlackHoleSpectrumPlot[{0.0, 0.95}, 35.0, \"RestEnergy\" -> 6.7, \"EmissivityIndex\" -> 4.0, \"Resolution\" -> 100, ImageSize -> 380]"}
    }],
  "SeeAlso" -> {"BlackHoleSpectrum", "BlackHolePolarizationPlot", "BlackHoleRender"}
|>];

(* 16. TraceTidalDisruption *)
buildSymbolNotebook[<|
  "Symbol" -> "TraceTidalDisruption",
  "Usage" -> {
    {
      RowBox[{"TraceTidalDisruption", "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["\[Theta]"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Theta]"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
      "integrates a 3D cloud of stellar test particles undergoing relativistic tidal disruption in Kerr spacetime."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Evolves a spherical cluster of free-falling test particles through Boyer-Lindquist Kerr geodesics, returning a 3D coordinate tensor across proper-time snapshots."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"StarRadius\"", "0.75", "initial radius of the spherical stellar test-particle cloud in geometric units"},
      {"\"Particles\"", "180", "number of stellar test particles in the cluster"},
      {"\"Snapshots\"", "48", "number of output proper-time snapshots recorded"},
      {"\"StepsPerSnapshot\"", "28", "number of geodesic integration steps per snapshot"},
      {"\"StepSize\"", "0.35", "Mino-time integration step size"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Integrate a bound tidal disruption sequence and inspect tensor dimensions {snapshots, particles, 3}:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "seq = TraceTidalDisruption[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 60, \"Snapshots\" -> 12]; Dimensions[seq]"},
      {"Delimiter"},
      {"Text", {"Measure tidal stretching over time via the spatial standard deviation of the stellar debris cloud:"}},
      {"Code", "Norm[StandardDeviation[#]] & /@ seq"},
      {"Delimiter"},
      {"Text", {"Compare the final cloud spread between a compact star (", inline["\"StarRadius\" -> 0.4"], ") and a fluffy giant (", inline["\"StarRadius\" -> 1.2"], "):"}},
      {"Code", "Table[sr -> Norm[StandardDeviation[Last[TraceTidalDisruption[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"StarRadius\" -> sr, \"Particles\" -> 60, \"Snapshots\" -> 12]]]], {sr, {0.4, 1.2}}]"},
      {"Delimiter"},
      {"Text", {"Plot the expanding tidal stream radius spread against snapshot index:"}},
      {"Code", "ListLinePlot[Norm[StandardDeviation[#]] & /@ TraceTidalDisruption[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 60, \"Snapshots\" -> 20], Frame -> True, FrameLabel -> {\"Snapshot\", \"Cloud Spread (M)\"}, ImageSize -> 320]"},
      {"Delimiter"},
      {"Text", {"Visualize the final snapshot of the disrupted stellar cloud directly with ", inline[sysLink["ListPointPlot3D"]], ":"}},
      {"Code", "ListPointPlot3D[Last[seq], Boxed -> False, PlotStyle -> Orange, ImageSize -> 300]"}
    }],
  "SeeAlso" -> {"BlackHoleTidalPlot3D", "TraceKerrOrbit", "BlackHoleOrbitPlot3D"}
|>];

(* 17. BlackHoleTidalPlot3D *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleTidalPlot3D",
  "Usage" -> {
    {
      RowBox[{"BlackHoleTidalPlot3D", "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["\[Theta]"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Theta]"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
      "renders a 3D visualization of a star being tidally disrupted around a rotating Kerr black hole and its ergosphere."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Displays the Kerr event horizon, translucent oblate ergosphere boundary, and the tidally stretched debris cloud."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"StarRadius\"", "0.75", "initial radius of the spherical stellar test-particle cloud in geometric units"},
      {"\"Particles\"", "180", "number of stellar test particles in the cluster"},
      {"\"Snapshots\"", "48", "number of proper-time snapshots computed along the disruption"},
      {"\"StepsPerSnapshot\"", "28", "number of geodesic integration steps per snapshot"},
      {"\"StepSize\"", "0.35", "Mino-time integration step size"},
      {"\"Snapshot\"", "-1", {"snapshot index to display (", inline["-1"], " for final snapshot, or ", inline[sysLink["All"]], " for full tidal stream envelope)"}},
      {sysLink["ImageSize"], "560", "width of the output 3D plot in points"},
      {sysLink["ViewPoint"], RowBox[{"{", RowBox[{"2.2", ",", " ", "-1.9", ",", " ", "1.15"}], "}"}], "3D camera viewing position"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the 3D scene"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Visualize a tidally stretched star wrapping in a bound 3D stream around a rotating Kerr black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleTidalPlot3D[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 80, \"Snapshots\" -> 28, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Compare an early intact snapshot (", inline["1"], ") against the late tidally stretched stream (", inline["-1"], ") side by side:"}},
      {"Code", "GraphicsRow[{Labeled[BlackHoleTidalPlot3D[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 60, \"Snapshots\" -> 24, \"Snapshot\" -> 1, ImageSize -> 240], \"Initial\", Top], Labeled[BlackHoleTidalPlot3D[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 60, \"Snapshots\" -> 24, \"Snapshot\" -> -1, ImageSize -> 240], \"Disrupted\", Top]}, ImageSize -> 520]"},
      {"Delimiter"},
      {"Text", {"Display the full swept tidal debris trajectory by setting ", inline["\"Snapshot\" -> All"], ":"}},
      {"Code", "BlackHoleTidalPlot3D[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 50, \"Snapshots\" -> 18, \"Snapshot\" -> All, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Simulate a plunging stellar disruption feeding directly toward the ergosphere:"}},
      {"Code", "BlackHoleTidalPlot3D[1.0, 0.95, 16.0, 1.25, -0.22, 0.09, 0.23, \"Particles\" -> 70, \"Snapshots\" -> 24, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"View the tidal debris stream from above the spin axis with a black background:"}},
      {"Code", "BlackHoleTidalPlot3D[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 70, \"Snapshots\" -> 24, ViewPoint -> {0, 0, 3.5}, Background -> Black, ImageSize -> 340]"}
    }],
  "SeeAlso" -> {"TraceTidalDisruption", "BlackHoleOrbitPlot3D", "TraceKerrOrbit"}
|>];

(* 18. BinaryBlackHoleWaveform *)
buildSymbolNotebook[<|
  "Symbol" -> "BinaryBlackHoleWaveform",
  "Usage" -> {
    {
      RowBox[{"BinaryBlackHoleWaveform", "[", RowBox[{SubscriptBox[ti["m"], "1"], ",", " ", SubscriptBox[ti["m"], "2"]}], "]"}],
      "computes an inspiral-merger-ringdown gravitational-wave strain time series and remnant properties for component masses in solar masses."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Returns an Association containing Time, HPlus, HCross, Frequency, ChirpMass, FinalMass, FinalSpin, RingdownFrequency, RingdownDampingTime, and PeakStrain."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Distance\"", "410.0", "luminosity distance to the binary merger in megaparsecs (Mpc)"},
      {"\"Inclination\"", "30.0", "orbital plane inclination angle relative to the line of sight in degrees"},
      {"\"Duration\"", "1.2", "waveform duration leading up to merger and ringdown in seconds"},
      {"\"SampleRate\"", "4096", "time-series sampling rate in Hz"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Compute GW150914 remnant properties and peak strain:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "wf = BinaryBlackHoleWaveform[36.0, 29.0]; KeyTake[wf, {\"ChirpMass\", \"FinalMass\", \"FinalSpin\", \"RingdownFrequency\", \"PeakStrain\"}]"},
      {"Delimiter"},
      {"Text", {"Plot the ", inline["\"HPlus\""], " and ", inline["\"HCross\""], " gravitational-wave polarizations over the final 0.15 seconds through merger and ringdown:"}},
      {"Code", "ListLinePlot[{Transpose[{Take[wf[\"Time\"], -600], Take[wf[\"HPlus\"], -600]}], Transpose[{Take[wf[\"Time\"], -600], Take[wf[\"HCross\"], -600]}]}, PlotLegends -> {\"h+\", \"hx\"}, Frame -> True, FrameLabel -> {\"Time (s)\", \"Strain\"}, ImageSize -> 360]"},
      {"Delimiter"},
      {"Text", {"Plot the instantaneous gravitational-wave chirp ", inline["\"Frequency\""], " rising into the quasinormal ringdown plateau:"}},
      {"Code", "ListLinePlot[Transpose[{wf[\"Time\"], wf[\"Frequency\"]}], Frame -> True, FrameLabel -> {\"Time (s)\", \"Frequency (Hz)\"}, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Compare chirp mass, final mass, spin, and ringdown frequency across four binary mass pairs in a ", inline[sysLink["Dataset"]], ":"}},
      {"Code", "Dataset[Table[With[{w = BinaryBlackHoleWaveform @@ pair}, <|\"Masses\" -> pair, \"ChirpMass\" -> w[\"ChirpMass\"], \"FinalMass\" -> w[\"FinalMass\"], \"FinalSpin\" -> w[\"FinalSpin\"], \"RingdownHz\" -> w[\"RingdownFrequency\"]|>], {pair, {{36, 29}, {30, 30}, {40, 10}, {12, 10}}}]]"},
      {"Delimiter"},
      {"Text", {"Verify inverse-distance ", inline["1 / r"], " strain scaling by halving the luminosity distance to 205 Mpc:"}},
      {"Code", "BinaryBlackHoleWaveform[36.0, 29.0, \"Distance\" -> 205.0][\"PeakStrain\"] / wf[\"PeakStrain\"]"},
      {"Delimiter"},
      {"Text", {"Compare peak ", inline["\"HCross\""], " amplitude for face-on (", inline["0\[Degree]"], ") versus edge-on (", inline["90\[Degree]"], ") inclination:"}},
      {"Code", "{Max[Abs[BinaryBlackHoleWaveform[36.0, 29.0, \"Inclination\" -> 0.0][\"HCross\"]]], Max[Abs[BinaryBlackHoleWaveform[36.0, 29.0, \"Inclination\" -> 90.0][\"HCross\"]]]}"}
    }],
  "SeeAlso" -> {"BinaryBlackHoleAudio", "BinaryBlackHoleWaveformPlot", "BinaryBlackHoleRender"}
|>];

(* 19. BinaryBlackHoleAudio *)
buildSymbolNotebook[<|
  "Symbol" -> "BinaryBlackHoleAudio",
  "Usage" -> {
    {
      RowBox[{"BinaryBlackHoleAudio", "[", RowBox[{SubscriptBox[ti["m"], "1"], ",", " ", SubscriptBox[ti["m"], "2"]}], "]"}],
      {"synthesizes a playable Wolfram ", inline[sysLink["Audio"]], " chirp waveform from a binary black hole merger."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Synthesizes a normalized gravitational-wave chirp audio signal directly from the inspiral, merger, and quasinormal-mode ringdown strain of a binary black hole coalescence."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Distance\"", "410.0", "luminosity distance to the binary merger in megaparsecs (Mpc)"},
      {"\"Inclination\"", "30.0", "orbital plane inclination angle relative to the line of sight in degrees"},
      {"\"Duration\"", "1.2", "waveform duration leading up to merger and ringdown in seconds"},
      {"\"SampleRate\"", "4096", "audio and strain sampling rate in Hz"},
      {"\"PitchShift\"", "1.0", "multiplicative frequency scaling factor for shifting heavy mergers into the audible range"},
      {"\"Polarization\"", "\"Plus\"", {"gravitational-wave strain polarization (", inline["\"Plus\""], " for h+ or ", inline["\"Cross\""], " for hx)"}}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Generate a playable audio chirp for a 36 + 29 solar mass merger:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BinaryBlackHoleAudio[36.0, 29.0, \"Duration\" -> 1.0]"},
      {"Delimiter"},
      {"Text", {"Synthesize a higher-pitched chirp from a lighter 12 + 10 solar mass binary black hole:"}},
      {"Code", "BinaryBlackHoleAudio[12.0, 10.0, \"Duration\" -> 1.0]"},
      {"Delimiter"},
      {"Text", {"Shift a heavy 80 + 65 solar mass merger upward into an easily audible pitch range using ", inline["\"PitchShift\""], ":"}},
      {"Code", "BinaryBlackHoleAudio[80.0, 65.0, \"PitchShift\" -> 2.0, \"Duration\" -> 1.0]"},
      {"Delimiter"},
      {"Text", {"Synthesize the cross gravitational-wave polarization instead of the default plus mode:"}},
      {"Code", "BinaryBlackHoleAudio[36.0, 29.0, \"Polarization\" -> \"Cross\", \"Inclination\" -> 20.0, \"Duration\" -> 1.0]"},
      {"Delimiter"},
      {"Text", {"Inspect the rising time-frequency chirp track with Wolfram's built-in ", inline[sysLink["Spectrogram"]], ":"}},
      {"Code", "Spectrogram[BinaryBlackHoleAudio[20.0, 18.0, \"Duration\" -> 1.0], ImageSize -> 360]"}
    }],
  "SeeAlso" -> {"BinaryBlackHoleWaveform", "BinaryBlackHoleWaveformPlot", "sys:Audio"}
|>];

(* 20. BinaryBlackHoleWaveformPlot *)
buildSymbolNotebook[<|
  "Symbol" -> "BinaryBlackHoleWaveformPlot",
  "Usage" -> {
    {
      RowBox[{"BinaryBlackHoleWaveformPlot", "[", RowBox[{SubscriptBox[ti["m"], "1"], ",", " ", SubscriptBox[ti["m"], "2"]}], "]"}],
      "plots gravitational-wave strain polarizations h+(t), hx(t) and instantaneous chirp frequency f(t)."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Displays the characteristic inspiral chirp, peak merger amplitude, and damped quasinormal-mode ringdown."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Distance\"", "410.0", "luminosity distance to the binary merger in megaparsecs (Mpc)"},
      {"\"Inclination\"", "30.0", "orbital plane inclination angle relative to the line of sight in degrees"},
      {"\"Duration\"", "1.2", "waveform duration leading up to merger and ringdown in seconds"},
      {"\"SampleRate\"", "4096", "time-series sampling rate in Hz"},
      {sysLink["ImageSize"], "580", "width of the combined waveform and frequency panels in points"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the plot panels"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Plot the gravitational-wave strain and chirp frequency of GW150914:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BinaryBlackHoleWaveformPlot[36.0, 29.0, ImageSize -> 400]"},
      {"Delimiter"},
      {"Text", {"Plot a lighter 12 + 10 solar mass merger reaching higher orbital and ringdown frequencies:"}},
      {"Code", "BinaryBlackHoleWaveformPlot[12.0, 10.0, ImageSize -> 400]"},
      {"Delimiter"},
      {"Text", {"Inspect an asymmetric 40 + 10 solar mass binary merger with lower remnant spin:"}},
      {"Code", "BinaryBlackHoleWaveformPlot[40.0, 10.0, ImageSize -> 400]"},
      {"Delimiter"},
      {"Text", {"Observe a nearly edge-on binary (", inline["85\[Degree]"], "), where the orange ", inline["hx"], " polarization is strongly suppressed:"}},
      {"Code", "BinaryBlackHoleWaveformPlot[36.0, 29.0, \"Inclination\" -> 85.0, ImageSize -> 400]"},
      {"Delimiter"},
      {"Text", {"Focus on the final 0.5 seconds around merger and ringdown with a pure black background:"}},
      {"Code", "BinaryBlackHoleWaveformPlot[36.0, 29.0, \"Duration\" -> 0.5, Background -> Black, ImageSize -> 400]"}
    }],
  "SeeAlso" -> {"BinaryBlackHoleWaveform", "BinaryBlackHoleAudio", "BinaryBlackHoleRender"}
|>];

(* 21. BlackHolePreset *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHolePreset",
  "Usage" -> {
    {
      RowBox[{"BlackHolePreset", "[", "]"}],
      "lists available astrophysical and benchmark black hole presets."
    },
    {
      RowBox[{"BlackHolePreset", "[", ti["name"], "]"}],
      {"returns ", inline[sysLink["Quantity"]], "-tagged physical scales and recommended render options for the named black hole."}
    },
    {
      RowBox[{"BlackHolePreset", "[", RowBox[{ti["name"], ",", " ", ti["prop"]}], "]"}],
      {"extracts a specific property such as ", inline["\"Mass\""], ", ", inline["\"ShadowAngularDiameter\""], ", or ", inline["\"RenderOptions\""], " for the named preset."}
    }
  },
  "Notes" -> {
    makeNoteCell[{"Includes M87*, SagittariusA* (alias SgrA*), CygnusX1 (alias CygX1), GW150914, TON618, and Gargantua."}],
    makeNoteCell[{"Each preset provides ", inline[sysLink["Quantity"]], "-tagged observables (", inline["\"Mass\""], ", ", inline["\"Distance\""], ", ", inline["\"SchwarzschildRadius\""], ", ", inline["\"OuterHorizonRadius\""], ", ", inline["\"ISCORadius\""], ", ", inline["\"ISCOOrbitalPeriod\""], ", ", inline["\"ShadowAngularDiameter\""], ", and ", inline["\"HawkingTemperature\""], ") directly compatible with ", inline[sysLink["UnitConvert"]], "."}],
    makeNoteCell[{"Splicing ", inline[RowBox[{sysLink["Sequence"], " ", "@@", " ", RowBox[{"BlackHolePreset", "[", RowBox[{ti["name"], ",", " ", "\"RenderOptions\""}], "]"}]}]], " directly into ", inline[pacLink["BlackHoleRender"]], " reproduces each object's spin, inclination, and jet configuration."}]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"List all built-in black hole presets and inspect M87*:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHolePreset[]"},
      {"Code", "BlackHolePreset[\"M87*\"]"},
      {"Delimiter"},
      {"Text", {"Render a preset directly by splicing its recommended ", inline["\"RenderOptions\""], " into ", inline[pacLink["BlackHoleRender"]], ":"}},
      {"Code", "BlackHoleRender[ImageSize -> {320, 180}, Sequence @@ BlackHolePreset[\"Gargantua\", \"RenderOptions\"]]"},
      {"Delimiter"},
      {"Text", {"Compare the relativistic appearances of three iconic black holes side by side:"}},
      {"Code", "GraphicsRow[Labeled[BlackHoleRender[ImageSize -> {220, 130}, Sequence @@ BlackHolePreset[#, \"RenderOptions\"]], #, Top] & /@ {\"M87*\", \"SagittariusA*\", \"Gargantua\"}, ImageSize -> 540]"},
      {"Delimiter"},
      {"Text", {"Build a comparison ", inline[sysLink["Dataset"]], " of horizon scales, shadow angular sizes, and ISCO orbital periods across all presets using ", inline[sysLink["UnitConvert"]], ":"}},
      {"Code", "Dataset[Table[With[{p = BlackHolePreset[name]}, <|\"Name\" -> name, \"Spin\" -> p[\"Spin\"], \"HorizonAU\" -> UnitConvert[p[\"OuterHorizonRadius\"], \"AstronomicalUnits\"], \"Shadow\" -> p[\"ShadowAngularDiameter\"], \"ISCOPeriod\" -> p[\"ISCOOrbitalPeriod\"]|>], {name, BlackHolePreset[]}]]"},
      {"Delimiter"},
      {"Text", {"Drive ", inline[pacLink["BlackHolePolarizationPlot"]], " with the spin and inclination of M87* to visualize its EHT-style magnetic polarization swirl:"}},
      {"Code", "With[{p = BlackHolePreset[\"M87*\"]}, BlackHolePolarizationPlot[\"Spin\" -> p[\"Spin\"], \"Inclination\" -> (\"Inclination\" /. p[\"RenderOptions\"]), \"Resolution\" -> {140, 140}, ImageSize -> 320]]"},
      {"Delimiter"},
      {"Text", {"Compare relativistic 6.4 keV Fe K\[Alpha] X-ray line broadening across Sagittarius A*, M87*, and Cygnus X-1:"}},
      {"Code", "With[{spins = BlackHolePreset[#, \"Spin\"] & /@ {\"SagittariusA*\", \"M87*\", \"CygnusX1\"}}, BlackHoleSpectrumPlot[spins, 35.0, \"Resolution\" -> 110, ImageSize -> 380]]"},
      {"Delimiter"},
      {"Text", {"Visualize the 3D Smarr Kerr horizon embedding for fast-spinning Cygnus X-1 (showing negative polar Gaussian curvature in crimson):"}},
      {"Code", "BlackHoleEmbeddingPlot3D[\"Type\" -> \"KerrHorizon\", \"Spin\" -> BlackHolePreset[\"CygnusX1\", \"Spin\"], ImageSize -> 340]"}
    }],
  "SeeAlso" -> {"BlackHoleProperties", "BlackHoleRender", "BlackHolePolarizationPlot", "BlackHoleSpectrumPlot", "BlackHoleEmbeddingPlot3D", "sys:Quantity", "sys:UnitConvert"}
|>];

(* 22. BlackHoleEmbeddingPlot3D *)
buildSymbolNotebook[<|
  "Symbol" -> "BlackHoleEmbeddingPlot3D",
  "Usage" -> {
    {
      RowBox[{"BlackHoleEmbeddingPlot3D", "[", "]"}],
      "renders a 3D curved-space Flamm paraboloid or Smarr Kerr horizon isometric embedding diagram."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Set \"Type\" -> \"Flamm\" for equatorial spatial slices (with optional charge) or \"Type\" -> \"KerrHorizon\" for Smarr's horizon surface colored by Gaussian curvature."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"Type\"", "\"Flamm\"", {"embedding diagram type (", inline["\"Flamm\""], " for equatorial spatial slice or ", inline["\"KerrHorizon\""], " for Smarr horizon surface)"}},
      {"\"Mass\"", "1.0", "black hole mass in geometric units"},
      {"\"Spin\"", "0.0", "dimensionless Kerr spin parameter a*"},
      {"\"Charge\"", "0.0", "dimensionless Kerr-Newman electric charge parameter q*"},
      {"\"MaxRadius\"", "12.0", "maximum radial extent plotted in Flamm's paraboloid mode"},
      {sysLink["ImageSize"], "560", "width of the output 3D embedding diagram in points"},
      {sysLink["ViewPoint"], RowBox[{"{", RowBox[{"2.2", ",", " ", "-2.0", ",", " ", "1.1"}], "}"}], "3D camera viewing position"},
      {sysLink["Background"], RowBox[{sysLink["RGBColor"], "[", RowBox[{"0.03", ",", " ", "0.04", ",", " ", "0.08"}], "]"}], "background color for the 3D scene"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Render Smarr's Kerr horizon showing crimson negative polar Gaussian curvature at ", inline["a* = 0.97"], ":"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleEmbeddingPlot3D[\"Type\" -> \"KerrHorizon\", \"Spin\" -> 0.97, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Render Schwarzschild's Flamm paraboloid with white horizon, gold photon-sphere, and orange ISCO rings:"}},
      {"Code", "BlackHoleEmbeddingPlot3D[\"Type\" -> \"Flamm\", ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Render a charged Reissner-Nordstr\[ODoubleDot]m Flamm paraboloid with ", inline["\"Charge\" -> 0.92"], ", shrinking the throat toward M:"}},
      {"Code", "BlackHoleEmbeddingPlot3D[\"Type\" -> \"Flamm\", \"Charge\" -> 0.92, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Render a moderate-spin Kerr horizon (", inline["a* = 0.5"], ") whose Gaussian curvature remains everywhere positive:"}},
      {"Code", "BlackHoleEmbeddingPlot3D[\"Type\" -> \"KerrHorizon\", \"Spin\" -> 0.5, ImageSize -> 340]"},
      {"Delimiter"},
      {"Text", {"Trace the flattening of Smarr's horizon and onset of negative polar curvature above ", inline[RowBox[{"a*", " ", "=", " ", RowBox[{RowBox[{sysLink["Sqrt"], "[", "3", "]"}], "/", "2"}]}]], " (", inline["0.866"], "):"}},
      {"Code", "GraphicsRow[Table[Labeled[BlackHoleEmbeddingPlot3D[\"Type\" -> \"KerrHorizon\", \"Spin\" -> a, ImageSize -> 160], \"a* = \" <> ToString[a], Top], {a, {0.0, 0.7, 0.87, 0.98}}], ImageSize -> 540]"},
      {"Delimiter"},
      {"Text", {"Zoom closer to the event horizon throat of Flamm's paraboloid with ", inline["\"MaxRadius\" -> 8.0"], " and a steeper viewing angle:"}},
      {"Code", "BlackHoleEmbeddingPlot3D[\"Type\" -> \"Flamm\", \"MaxRadius\" -> 8.0, ViewPoint -> {2.5, -2.0, 2.2}, ImageSize -> 340]"}
    }],
  "SeeAlso" -> {"BlackHoleProperties", "BlackHoleOrbitPlot3D", "BlackHoleRender"}
|>];

(* Guide page: Guides/EventHorizonLink.nb *)
guideURI = pacletName <> "/guide/" <> pacletShort;
guideNB = Notebook[
  {
    Cell[
      CellGroupData[
        {
          Cell["Categorization", "CategorizationSection", CellID -> nextID[]],
          Cell["Guide", "Categorization", CellLabel -> "Entity Type", CellID -> nextID[]],
          Cell[pacletName, "Categorization", CellLabel -> "Paclet Name", CellID -> nextID[]],
          Cell[contextName, "Categorization", CellLabel -> "Context", CellID -> nextID[]],
          Cell[guideURI, "Categorization", CellLabel -> "URI", CellID -> nextID[]]
        },
        Closed
      ]
    ],
    Cell[
      CellGroupData[
        {
          Cell["EventHorizonLink", "GuideTitle", CellID -> nextID[]],
          Cell[
            TextData[{
              "The ",
              inline[pacletShort],
              " paclet brings fast relativistic black hole simulations directly into the Wolfram Language, letting you interactively explore Schwarzschild and rotating Kerr spacetimes, trace gravitationally lensed light rays, and visualize Doppler-beamed accretion disks and Einstein rings."
            }],
            "GuideAbstract",
            CellID -> nextID[]
          ],
          Cell[
            CellGroupData[
              {
                Cell["Relativistic Visualization", "GuideFunctionsSubsection", CellID -> nextID[]],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleRender"]], "InlineGuideFunction"],
                    " \[LongDash] raytrace Schwarzschild and rotating Kerr black holes with accretion disks, polar jets, and diagnostic maps"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BinaryBlackHoleRender"]], "InlineGuideFunction"],
                    " \[LongDash] raytrace orbiting binary black holes with eyebrow shadows and circumbinary disks"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["WormholeRender"]], "InlineGuideFunction"],
                    " \[LongDash] raytrace a traversable Morris-Thorne wormhole connecting two distinct skies"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHolePolarizationPlot"]], "InlineGuideFunction"],
                    " \[LongDash] render EHT-style polarized synchrotron intensity and EVPA swirl maps"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleSpectrumPlot"]], "InlineGuideFunction"],
                    " \[LongDash] plot relativistically broadened 6.4 keV Fe K-alpha X-ray emission line profiles"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleTidalPlot3D"]], "InlineGuideFunction"],
                    " \[LongDash] visualize 3D stellar tidal disruption and spaghettification around a Kerr black hole"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BinaryBlackHoleWaveformPlot"]], "InlineGuideFunction"],
                    " \[LongDash] plot gravitational-wave chirp strain and instantaneous frequency"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleEmbeddingPlot3D"]], "InlineGuideFunction"],
                    " \[LongDash] render 3D Flamm paraboloid and Smarr Kerr horizon embeddings"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleGeodesicPlot"]], "InlineGuideFunction"],
                    " \[LongDash] plot gravitationally lensed null geodesic bundles around an event horizon and photon sphere"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleOrbitPlot"]], "InlineGuideFunction"],
                    " \[LongDash] plot relativistic massive-particle orbits including perihelion precession and zoom-whirl trajectories"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleOrbitPlot3D"]], "InlineGuideFunction"],
                    " \[LongDash] render 3D precessing Kerr orbits with the event horizon and oblate ergosphere"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ]
              },
              Open
            ]
          ],
          Cell[
            CellGroupData[
              {
                Cell["Geodesic Integration & Metric Properties", "GuideFunctionsSubsection", CellID -> nextID[]],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleProperties"]], "InlineGuideFunction"],
                    " \[LongDash] compute exact Kerr and Schwarzschild horizons, photon orbits, ergosphere, and ISCO radii"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleShadowCurve"]], "InlineGuideFunction"],
                    " \[LongDash] compute Bardeen's exact analytical Kerr shadow boundary"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["TraceNullGeodesic"]], "InlineGuideFunction"],
                    " \[LongDash] integrate individual equatorial Schwarzschild null geodesics"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["TraceMassiveOrbit"]], "InlineGuideFunction"],
                    " \[LongDash] integrate equatorial Schwarzschild timelike (massive-particle) geodesics"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["TraceKerrOrbit"]], "InlineGuideFunction"],
                    " \[LongDash] integrate 3D Kerr timelike geodesics exhibiting Lense-Thirring precession"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleSpectrum"]], "InlineGuideFunction"],
                    " \[LongDash] compute relativistically broadened emission line spectra"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["TraceTidalDisruption"]], "InlineGuideFunction"],
                    " \[LongDash] integrate 3D stellar particle clouds undergoing Kerr tidal disruption"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BinaryBlackHoleWaveform"]], "InlineGuideFunction"],
                    " \[LongDash] compute binary black hole inspiral, merger, and QNM ringdown waveforms"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BinaryBlackHoleAudio"]], "InlineGuideFunction"],
                    " \[LongDash] synthesize audible gravitational-wave chirp sounds"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHolePreset"]], "InlineGuideFunction"],
                    " \[LongDash] retrieve Quantity-tagged physical scales for M87*, Sagittarius A*, GW150914, and more"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["EventHorizonLibraryVersion"]], "InlineGuideFunction"],
                    " \[LongDash] verify the loaded simulation engine version"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ]
              },
              Open
            ]
          ],
          Cell[
            CellGroupData[
              {
                Cell["Tech Notes", "GuideTutorialsSection", CellID -> nextID[]],
                Cell[TextData[tutorialLink[tutorialTitle]], "GuideTutorial", CellID -> nextID[]]
              },
              Open
            ]
          ]
        },
        Open
      ]
    ]
  },
  Saveable -> True,
  StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "GuidePageStylesExt.nb", CharacterEncoding -> "UTF-8"],
  TaggingRules -> <|
    "Metadata" -> <|
      "context" -> contextName,
      "uri" -> guideURI,
      "type" -> "Guide",
      "title" -> "EventHorizonLink",
      "paclet" -> pacletName
    |>
  |>
];

Export[FileNameJoin[{guideDir, pacletShort <> ".nb"}], guideNB];
Print["Generated guide page: ", pacletShort, ".nb"];

(* Tutorial page: Tutorials/IntroductionToBlackHolePhysics.nb *)
makeTextCell[parts_] := Cell[TextData[asParts[parts]], "Text", CellID -> nextID[]];

makeDefBox[rows_List, caption_String] := Sequence[
  Cell[
    BoxData[
      GridBox[
        Map[
          Function[{row},
            {row[[1]], Cell[TextData[asParts[row[[2]]]], "TableText"]}
          ],
          rows
        ]
      ]
    ],
    "DefinitionBox",
    GridBoxOptions -> {
      GridBoxDividers -> {
        "Columns" -> {{False}},
        "ColumnsIndexed" -> {},
        "Rows" -> {{False}},
        "RowsIndexed" -> {}
      }
    },
    CellID -> nextID[]
  ],
  Cell[caption, "Caption", CellID -> nextID[]]
];

tutLbl = 0;
makeTutExample[captionParts_, code_String] := (
  tutLbl++;
  Cell[
    CellGroupData[
      {
        Cell[TextData[asParts[captionParts]], "MathCaption", CellID -> nextID[]],
        evalExamplePair[code, tutLbl]
      },
      Open
    ]
  ]
);

tutorialNB = Notebook[
  {
    Cell[
      CellGroupData[
        {
          Cell[tutorialTitle, "Title", CellID -> nextID[]],
          makeTextCell[{
            "In general relativity, a black hole is a region of spacetime where gravity bends causal light cones so strongly that nothing\[LongDash]not even light\[LongDash]can escape across its event horizon. Despite the richness of curved spacetime, stationary electrovacuum black holes are completely described by just three numbers under the no-hair theorem: total mass ",
            inline[ti["m"]],
            ", dimensionless spin ",
            inline[RowBox[{"a*", " ", "=", " ", RowBox[{ti["J"], "/", SuperscriptBox[ti["m"], "2"]}]}]],
            ", and dimensionless electric charge ",
            inline[RowBox[{"q*", " ", "=", " ", RowBox[{ti["Q"], "/", ti["m"]}]}]],
            ". Most calculations in this tutorial use natural geometric units (",
            inline[RowBox[{"G", " ", "=", " ", RowBox[{"c", " ", "=", " ", "1"}]}]],
            "), where mass, length, and time all scale with gravitational radius ",
            inline[ti["M"]],
            ". The ",
            inline[pacLink["BlackHolePreset"]],
            " database translates those dimensionless solutions directly into physical ",
            inline[sysLink["Quantity"]],
            " values for real astrophysical objects."
          }],
          makeTutExample[
            {"Load the ", inline[guideLink["EventHorizonLink"]], " paclet and confirm that the numerical simulation engine is active:"},
            "Needs[\"ArnoudBuzing`EventHorizonLink`\"]; EventHorizonLibraryVersion[]"
          ],

          (* Section 1: Spacetime Geometry and Characteristic Radii *)
          Cell[
            CellGroupData[
              {
                Cell["Spacetime Geometry and Characteristic Radii", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "A non-rotating Schwarzschild black hole (",
                  inline["a* = 0"],
                  ") has its spherical event horizon at ",
                  inline["r = 2M"],
                  ". Light can orbit unstably on circles at the photon sphere (",
                  inline["r = 3M"],
                  "), while matter cannot sustain stable circular orbits inside the innermost stable circular orbit (ISCO) at ",
                  inline["r = 6M"],
                  ". Adding rotation produces the axisymmetric Kerr geometry: the outer horizon contracts to ",
                  inline[RowBox[{SubscriptBox[ti["r"], "+"], " ", "=", " ", RowBox[{ti["m"], " ", "+", " ", RowBox[{sysLink["Sqrt"], "[", RowBox[{SuperscriptBox[ti["m"], "2"], " ", "-", " ", SuperscriptBox[ti["a"], "2"]}], "]"}]}]}]],
                  " (approaching ",
                  inline["M"],
                  " at extremal spin), and spacetime frame dragging creates an oblate ergosphere inside which no observer can remain stationary relative to infinity. Co-rotating accretion disks can orbit far deeper inside the gravitational well, whereas counter-rotating disks are pushed outward."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["BlackHoleProperties"], "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", ti["q"]}], "]"}],
                      "return Schwarzschild, Kerr, or Kerr-Newman characteristic radii"
                    },
                    {
                      RowBox[{pacLink["BlackHoleEmbeddingPlot3D"], "[", RowBox[{"\"Type\"", " ", "->", " ", "\"Flamm\""}], "]"}],
                      "render a 3D curved spatial slice (Flamm paraboloid) or Smarr Kerr horizon embedding"
                    }
                  },
                  "Spacetime characteristic scales and isometric curvature embeddings."
                ],
                makeTutExample[
                  {"Compare characteristic horizons, photon orbits, ISCO radii, and critical capture impact parameters across Schwarzschild, high-spin Kerr, and charged Kerr-Newman black holes:"},
                  "Dataset[Table[With[{p = BlackHoleProperties[1.0, First[cfg], Last[cfg]]}, <|\"Config (a*, q*)\" -> cfg, \"r+\" -> p[\"OuterHorizon\"], \"Ergosphere\" -> p[\"EquatorialErgosphere\"], \"ProgradeISCO\" -> p[\"ProgradeISCO\"], \"RetrogradeISCO\" -> p[\"RetrogradeISCO\"]|>], {cfg, {{0.0, 0.0}, {0.98, 0.0}, {-0.95, 0.0}, {0.4, 0.85}}}]]"
                ],
                makeTutExample[
                  {"Plot how frame dragging shifts the prograde ISCO and photon orbit continuously as spin ", inline["a*"], " varies from retrograde (", inline["-0.99"], ") to maximally prograde (", inline["0.99"], "):"},
                  "Plot[{BlackHoleProperties[1.0, a][\"OuterHorizon\"], BlackHoleProperties[1.0, a][\"ProgradePhotonOrbit\"], BlackHoleProperties[1.0, a][\"ProgradeISCO\"]}, {a, -0.99, 0.99}, PlotLegends -> {\"OuterHorizon\", \"PhotonOrbit\", \"ISCO\"}, Frame -> True, FrameLabel -> {\"Dimensionless Spin a*\", \"Radius (M)\"}, ImageSize -> 360]"
                ],
                makeTutExample[
                  {"Visualize spatial curvature around a Schwarzschild horizon with Flamm's paraboloid alongside Smarr's isometric Kerr horizon embedding (crimson regions mark negative polar Gaussian curvature above ", inline["a* > 0.866"], "):"},
                  "GraphicsRow[{Labeled[BlackHoleEmbeddingPlot3D[\"Type\" -> \"Flamm\", ImageSize -> 240], \"Schwarzschild Flamm Slice\", Top], Labeled[BlackHoleEmbeddingPlot3D[\"Type\" -> \"KerrHorizon\", \"Spin\" -> 0.97, ImageSize -> 240], \"Smarr Kerr Horizon (a* = 0.97)\", Top]}, ImageSize -> 520]"
                ]
              },
              Open
            ]
          ],

          (* Section 2: Gravitational Lensing and the Black Hole Shadow *)
          Cell[
            CellGroupData[
              {
                Cell["Gravitational Lensing and the Black Hole Shadow", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "In general relativity, photons travel along null geodesics of curved spacetime rather than Euclidean straight lines. In Schwarzschild spacetime, an incoming ray with impact parameter ",
                  inline[ti["b"]],
                  " smaller than the critical capture threshold ",
                  inline[RowBox[{SubscriptBox[ti["b"], "c"], " ", "=", " ", RowBox[{"3", " ", RowBox[{sysLink["Sqrt"], "[", "3", "]"}], " ", ti["m"]}]}]],
                  " (",
                  inline["\[TildeTilde] 5.196 M"],
                  ") spirals inevitably across the event horizon. Rays grazing just outside ",
                  inline[SubscriptBox[ti["b"], "c"]],
                  " wind multiple times around the unstable photon sphere before escaping, casting a dark circular shadow of apparent radius ",
                  inline[SubscriptBox[ti["b"], "c"]],
                  " on an observer's sky. When the black hole spins, frame dragging shifts the photon capture boundary sideways and flattens its prograde side into Bardeen's characteristic D-shaped shadow."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["TraceNullGeodesic"], "[", RowBox[{ti["m"], ",", " ", ti["b"]}], "]"}],
                      {"integrate an equatorial null geodesic returning ", inline[RowBox[{"{", RowBox[{ti["x"], ",", " ", ti["y"]}], "}"}]], " points"}
                    },
                    {
                      RowBox[{pacLink["BlackHoleGeodesicPlot"], "[", ti["m"], "]"}],
                      "plot a bundle of captured (orange) and deflected (cyan) light rays"
                    },
                    {
                      RowBox[{pacLink["BlackHoleShadowCurve"], "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", ti["inc"]}], "]"}],
                      "compute Bardeen's exact analytical Kerr or Kerr-Newman shadow contour"
                    }
                  },
                  "Null geodesic integration and analytical shadow boundaries."
                ],
                makeTutExample[
                  {"Visualize how parallel incoming light rays bend around the dashed 3M photon sphere and either escape or plunge across the 2M horizon:"},
                  "BlackHoleGeodesicPlot[1.0, ImageSize -> 380]"
                ],
                makeTutExample[
                  {"Test Einstein's weak-field gravitational deflection law ", inline[RowBox[{"\[Delta]\[Phi]", " ", "\[TildeTilde]", " ", RowBox[{"4", " ", ti["M"], "/", ti["b"]}]}]], " using a geodesic traced at impact parameter ", inline["b = 15M"], ":"},
                  "With[{pts = TraceNullGeodesic[1.0, 15.0, \"StartX\" -> 60.0, \"MaxSteps\" -> 4000]}, With[{d = Last[pts] - pts[[-2]]}, <|\"MeasuredRadians\" -> -ArcTan[d[[1]], d[[2]]], \"Einstein4MOverB\" -> 4.0/15.0|>]]"
                ],
                makeTutExample[
                  {"Compare Bardeen's exact equatorial shadow curve from non-rotating Schwarzschild (", inline["a* = 0"], ") to near-extremal Kerr (", inline["a* = 0.99"], "):"},
                  "ListLinePlot[Table[BlackHoleShadowCurve[1.0, a, 0.0], {a, {0.0, 0.7, 0.99}}], PlotLegends -> {\"a* = 0.0\", \"a* = 0.7\", \"a* = 0.99\"}, AspectRatio -> Automatic, Frame -> True, FrameLabel -> {\"\[Alpha] / M\", \"\[Beta] / M\"}, ImageSize -> 340]"
                ]
              },
              Open
            ]
          ],

          (* Section 3: Relativistic Orbits and Frame Dragging *)
          Cell[
            CellGroupData[
              {
                Cell["Relativistic Orbits and Frame Dragging", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "Unlike Newtonian ",
                  inline["1/r"],
                  " gravity, where bound two-body orbits form closed ellipses, massive test particles in general relativity feel an extra attractive centrifugal barrier term proportional to ",
                  inline[RowBox[{"-", RowBox[{"3", " ", ti["M"], " ", SuperscriptBox[ti["h"], "2"], "/", SuperscriptBox[ti["r"], "4"]}]}]],
                  ". Eccentric orbits fail to close and precess forward at every periapsis passage\[LongDash]producing rosette orbits and extreme zoom-whirl trajectories that wind rapidly near the barrier before flying outward again. Around a spinning Kerr black hole, any orbit inclined out of the equatorial plane also experiences Lense-Thirring gravitomagnetic precession as spacetime itself drags the orbital plane around the spin axis."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["TraceMassiveOrbit"], "[", RowBox[{ti["m"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
                      "integrate an equatorial Schwarzschild timelike orbit"
                    },
                    {
                      RowBox[{pacLink["BlackHoleOrbitPlot"], "[", RowBox[{ti["m"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
                      "plot a precessing, zoom-whirl, or plunging 2D orbit"
                    },
                    {
                      RowBox[{pacLink["TraceKerrOrbit"], "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["\[Theta]"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Theta]"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
                      "integrate a 3D inclined Boyer-Lindquist Kerr geodesic"
                    },
                    {
                      RowBox[{pacLink["BlackHoleOrbitPlot3D"], "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", SubscriptBox[ti["r"], "0"], ",", " ", SubscriptBox[ti["\[Theta]"], "0"], ",", " ", SubscriptBox[ti["v"], "r"], ",", " ", SubscriptBox[ti["v"], "\[Theta]"], ",", " ", SubscriptBox[ti["v"], "\[Phi]"]}], "]"}],
                      "render a 3D Kerr orbit with event horizon and oblate ergosphere"
                    }
                  },
                  "Timelike relativistic orbits in Schwarzschild and Kerr spacetimes."
                ],
                makeTutExample[
                  {"Compare classic general-relativistic perihelion precession against a multi-whirl zoom-whirl orbit in Schwarzschild spacetime:"},
                  "GraphicsRow[{Labeled[BlackHoleOrbitPlot[1.0, 14.0, 0.0, 0.295, \"MaxSteps\" -> 2600, ImageSize -> 240], \"Perihelion Precession\", Top], Labeled[BlackHoleOrbitPlot[1.0, 18.0, 0.0, 0.2335, \"MaxSteps\" -> 2600, ImageSize -> 240], \"Zoom-Whirl Orbit\", Top]}, ImageSize -> 520]"
                ],
                makeTutExample[
                  {"Render a 3D inclined orbit exhibiting Lense-Thirring nodal precession around a spinning (", inline["a* = 0.95"], ") Kerr black hole and its translucent oblate ergosphere:"},
                  "BlackHoleOrbitPlot3D[1.0, 0.95, 11.0, 0.95, 0.0, 0.14, 0.28, \"MaxSteps\" -> 1500, ImageSize -> 340]"
                ]
              },
              Open
            ]
          ],

          (* Section 4: Accretion Disks, Doppler Beaming, and Raytracing *)
          Cell[
            CellGroupData[
              {
                Cell["Accretion Disks, Doppler Beaming, and Raytracing", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "Real astrophysical black holes often glow brilliantly because magnetized plasma spirals inward through an accretion disk, heating by viscous friction up to the ISCO. Backward relativistic raytracing from an observer's image plane reveals two dramatic relativistic effects simultaneously. First, strong gravitational lensing bends light emitted from behind the black hole up over the north pole and down under the south pole, wrapping the rear accretion disk into an apparent halo above and below the shadow. Second, relativistic Doppler beaming (",
                  inline[RowBox[{SuperscriptBox[ti["g"], "4"], " ", "intensity scaling"}]],
                  ") makes the approaching half of the swirling disk far brighter and bluer than the receding half, while frame dragging along twisted magnetic field lines can launch collimated polar jets along the spin axis."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["BlackHoleRender"], "[", RowBox[{ti["opt"], " ", "->", " ", ti["val"], ",", " ", "\[Ellipsis]"}], "]"}],
                      "raytrace Schwarzschild, Kerr, or Kerr-Newman black holes with accretion disks, jets, thick tori, and diagnostic maps"
                    }
                  },
                  "General-relativistic raytracing engine."
                ],
                makeTutExample[
                  {"Compare a non-spinning Schwarzschild disk, a fast-spinning (", inline["a* = 0.98"], ") Kerr disk with strong Doppler beaming, and an active galactic nucleus configuration with relativistic polar jets:"},
                  "GraphicsRow[{Labeled[BlackHoleRender[ImageSize -> {200, 112}, \"Spin\" -> 0.0], \"Schwarzschild (a* = 0)\", Top], Labeled[BlackHoleRender[ImageSize -> {200, 112}, \"Spin\" -> 0.98, \"Inclination\" -> 12.0], \"Kerr (a* = 0.98)\", Top], Labeled[BlackHoleRender[ImageSize -> {200, 112}, \"Spin\" -> 0.95, \"Jets\" -> 1.8, \"Inclination\" -> 18.0], \"Polar Jets\", Top]}, ImageSize -> 540]"
                ],
                makeTutExample[
                  {"Switch ", inline["\"RenderMode\""], " to inspect the false-color gravitational+Doppler ", inline["\"Redshift\""], " shift map and discrete photon ", inline["\"WindingNumber\""], " bands (showing the n = 1 and n = 2 photon rings):"},
                  "GraphicsRow[{Labeled[BlackHoleRender[ImageSize -> {220, 124}, \"Spin\" -> 0.92, \"RenderMode\" -> \"Redshift\"], \"Redshift Factor g\", Top], Labeled[BlackHoleRender[ImageSize -> {220, 124}, \"Spin\" -> 0.92, \"RenderMode\" -> \"WindingNumber\"], \"Photon Winding Number\", Top]}, ImageSize -> 500]"
                ]
              },
              Open
            ]
          ],

          (* Section 5: Observational Probes: Polarization and X-Ray Spectroscopy *)
          Cell[
            CellGroupData[
              {
                Cell["Observational Probes: Polarization and X-Ray Spectroscopy", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "Astronomers probe event-horizon physics using two complementary signatures. At millimeter wavelengths, Very Long Baseline Interferometry (such as the Event Horizon Telescope) maps linearly polarized synchrotron emission from hot electrons spiraling around magnetic fields; parallel-transporting those polarization ticks through curved Kerr spacetime via the conserved Walker-Penrose constant produces characteristic azimuthal swirl patterns governed by magnetic field geometry and spin. In X-ray astronomy, fluorescent 6.4 keV Fe K",
                  "\[Alpha]",
                  " emission from the inner accretion disk is broadened asymmetrically by Doppler shifts and gravitational redshift, creating a skewed red wing whose low-energy cutoff directly measures how close the ISCO sits to the horizon\[LongDash]and therefore measures black hole spin."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["BlackHolePolarizationPlot"], "[", RowBox[{ti["opts"], " ", "\[Ellipsis]"}], "]"}],
                      "render EHT-style polarized synchrotron intensity and EVPA swirl maps via Walker-Penrose transport"
                    },
                    {
                      RowBox[{pacLink["BlackHoleSpectrum"], "[", RowBox[{ti["a"], ",", " ", ti["inc"]}], "]"}],
                      "compute relativistically broadened 6.4 keV Fe K-alpha line flux vs energy"
                    },
                    {
                      RowBox[{pacLink["BlackHoleSpectrumPlot"], "[", RowBox[{RowBox[{"{", RowBox[{SubscriptBox[ti["a"], "1"], ",", " ", "\[Ellipsis]"}], "}"}], ",", " ", ti["inc"]}], "]"}],
                      "plot and overlay broadened X-ray emission line profiles across spins"
                    }
                  },
                  "Horizon-scale polarimetry and relativistic X-ray spectroscopy."
                ],
                makeTutExample[
                  {"Simulate an EHT-style linear polarization swirl map for a helical magnetic field around a spinning black hole:"},
                  "BlackHolePolarizationPlot[\"Spin\" -> 0.90, \"MagneticField\" -> \"Helical\", \"Resolution\" -> {120, 120}, ImageSize -> 320]"
                ],
                makeTutExample[
                  {"Overlay broadened 6.4 keV Fe K-alpha profiles across spins ", inline["{0.0, 0.7, 0.98}"], " to see how higher spin extends the redshifted low-energy tail:"},
                  "BlackHoleSpectrumPlot[{0.0, 0.7, 0.98}, 35.0, \"Resolution\" -> 110, ImageSize -> 380]"
                ]
              },
              Open
            ]
          ],

          (* Section 6: Tidal Disruption, Binary Mergers, and Gravitational Waves *)
          Cell[
            CellGroupData[
              {
                Cell["Tidal Disruption, Binary Mergers, and Gravitational Waves", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "Strong gravity acts violently on extended stars and binary black hole pairs. When a star ventures inside a supermassive black hole's tidal radius, differential gravity across its diameter exceeds stellar self-gravity, stretching the star into a luminous 3D debris stream in a tidal disruption event (TDE). On cosmological scales, orbiting binary black holes distort background light into twin primary shadows with secondary eyebrow-shaped lensing arcs while radiating orbital energy as gravitational waves. As separation shrinks, both wave amplitude and frequency chirp upward until the horizons coalesce and ring down at the damped quasinormal-mode frequency of the final Kerr remnant."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["TraceTidalDisruption"], "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", "\[Ellipsis]"}], "]"}],
                      "evolve a 3D cloud of stellar test particles undergoing Kerr tidal disruption"
                    },
                    {
                      RowBox[{pacLink["BlackHoleTidalPlot3D"], "[", RowBox[{ti["m"], ",", " ", ti["a"], ",", " ", "\[Ellipsis]"}], "]"}],
                      "visualize the 3D disrupted stellar stream around a spinning black hole"
                    },
                    {
                      RowBox[{pacLink["BinaryBlackHoleRender"], "[", RowBox[{ti["opts"], " ", "\[Ellipsis]"}], "]"}],
                      "raytrace an orbiting binary black hole system with circumbinary disk"
                    },
                    {
                      RowBox[{pacLink["BinaryBlackHoleWaveform"], "[", RowBox[{SubscriptBox[ti["m"], "1"], ",", " ", SubscriptBox[ti["m"], "2"]}], "]"}],
                      "compute inspiral-merger-ringdown strain ", inline["h+"], ", ", inline["hx"], ", chirp frequency, and remnant properties"
                    },
                    {
                      RowBox[{pacLink["BinaryBlackHoleWaveformPlot"], "[", RowBox[{SubscriptBox[ti["m"], "1"], ",", " ", SubscriptBox[ti["m"], "2"]}], "]"}],
                      "plot gravitational-wave strain and instantaneous chirp frequency"
                    },
                    {
                      RowBox[{pacLink["BinaryBlackHoleAudio"], "[", RowBox[{SubscriptBox[ti["m"], "1"], ",", " ", SubscriptBox[ti["m"], "2"]}], "]"}],
                      {"synthesize a playable ", inline[sysLink["Audio"]], " chirp from a binary black hole merger"}
                    }
                  },
                  "Tidal disruption events, binary black hole optics, and gravitational waves."
                ],
                makeTutExample[
                  {"Visualize a 3D stellar cluster being tidally stretched past a rapidly spinning Kerr black hole:"},
                  "BlackHoleTidalPlot3D[1.0, 0.95, 11.0, 1.0, -0.03, 0.13, 0.30, \"Particles\" -> 70, \"Snapshots\" -> 24, ImageSize -> 340]"
                ],
                makeTutExample[
                  {"Render an orbiting binary black hole system surrounded by a circumbinary accretion disk:"},
                  "BinaryBlackHoleRender[ImageSize -> {300, 168}, \"Separation\" -> 4.6]"
                ],
                makeTutExample[
                  {"Plot the gravitational-wave strain polarizations and rising chirp frequency for the landmark GW150914 (36 + 29 solar mass) merger:"},
                  "BinaryBlackHoleWaveformPlot[36.0, 29.0, ImageSize -> 400]"
                ],
                makeTutExample[
                  {"Synthesize the corresponding audible gravitational-wave chirp signal:"},
                  "BinaryBlackHoleAudio[36.0, 29.0, \"Duration\" -> 1.0]"
                ]
              },
              Open
            ]
          ],

          (* Section 7: Astrophysical Black Holes and Traversable Wormholes *)
          Cell[
            CellGroupData[
              {
                Cell["Astrophysical Black Holes and Traversable Wormholes", "Section", CellID -> nextID[]],
                makeTextCell[{
                  "Connecting geometric-unit simulations to real astronomical targets simply requires scaling by ",
                  inline[RowBox[{SubscriptBox[ti["r"], "g"], " ", "=", " ", RowBox[{ti["G"], " ", ti["M"], "/", SuperscriptBox[ti["c"], "2"]}]}]],
                  ". Across the universe, black holes span more than nine orders of magnitude in mass\[LongDash]from stellar-mass X-ray binaries like Cygnus X-1 (",
                  inline["21 M\[CircleDot]"],
                  ") to the Milky Way's Sagittarius A* (",
                  inline["4.15 \[Times] 10^6 M\[CircleDot]"],
                  ") and M87* (",
                  inline["6.5 \[Times] 10^9 M\[CircleDot]"],
                  "). For comparison with horizon-bounded black holes, Einstein's equations also permit theoretical horizonless topological bridges such as Ellis / Morris-Thorne traversable wormholes, where null geodesics pass cleanly through a smooth throat linking two distant regions of spacetime."
                }],
                makeDefBox[
                  {
                    {
                      RowBox[{pacLink["BlackHolePreset"], "[", ti["name"], "]"}],
                      {"retrieve ", inline[sysLink["Quantity"]], "-tagged observables and render presets for named black holes"}
                    },
                    {
                      RowBox[{pacLink["WormholeRender"], "[", RowBox[{ti["opts"], " ", "\[Ellipsis]"}], "]"}],
                      "raytrace a traversable Morris-Thorne wormhole linking two skies"
                    }
                  },
                  "Astrophysical preset catalog and traversable wormhole raytracing."
                ],
                makeTutExample[
                  {"Build a physical summary table across all built-in black hole presets with real ", inline[sysLink["Quantity"]], " units:"},
                  "Dataset[Table[With[{p = BlackHolePreset[name]}, <|\"Name\" -> name, \"Mass\" -> p[\"Mass\"], \"Spin\" -> p[\"Spin\"], \"Shadow\" -> p[\"ShadowAngularDiameter\"], \"ISCOPeriod\" -> p[\"ISCOOrbitalPeriod\"]|>], {name, BlackHolePreset[]}]]"
                ],
                makeTutExample[
                  {"Render three iconic presets side by side using their recommended spin, inclination, and jet parameters:"},
                  "GraphicsRow[Labeled[BlackHoleRender[ImageSize -> {200, 112}, Sequence @@ BlackHolePreset[#, \"RenderOptions\"]], #, Top] & /@ {\"M87*\", \"SagittariusA*\", \"Gargantua\"}, ImageSize -> 540]"
                ],
                makeTutExample[
                  {"Contrast black hole event horizons with a traversable Morris-Thorne wormhole flythrough from Universe A (", inline["l = 6"], "), through the throat (", inline["l = 0"], "), and into Universe B (", inline["l = -6"], "):"},
                  "GraphicsRow[Table[Labeled[WormholeRender[ImageSize -> {200, 112}, \"CameraPosition\" -> l], \"l = \" <> ToString[l], Top], {l, {6.0, 0.0, -6.0}}], ImageSize -> 540]"
                ]
              },
              Open
            ]
          ],

          Cell[
            CellGroupData[
              {
                Cell["Related Guides", "TutorialMoreAboutSection", CellID -> nextID[]],
                Cell[TextData[guideLink["EventHorizonLink Black Hole Simulation"]], "TutorialMoreAbout", CellID -> nextID[]]
              },
              Open
            ]
          ]
        },
        Open
      ]
    ],
    Cell[
      CellGroupData[
        {
          Cell["Metadata", "MetadataSection", CellID -> nextID[]],
          Cell[
            TextData[{
              "New in: ",
              Cell["1.5.3", "HistoryData", CellTags -> "New"],
              " | Modified in: ",
              Cell[" ", "HistoryData", CellTags -> "Modified"],
              " | Obsolete in: ",
              Cell[" ", "HistoryData", CellTags -> "Obsolete"]
            }],
            "History",
            CellID -> nextID[]
          ],
          Cell[
            CellGroupData[
              {
                Cell["Categorization", "CategorizationSection", CellID -> nextID[]],
                Cell["Tech Note", "Categorization", CellLabel -> "Entity Type", CellID -> nextID[]],
                Cell[pacletName, "Categorization", CellLabel -> "Paclet Name", CellID -> nextID[]],
                Cell[contextName, "Categorization", CellLabel -> "Context", CellID -> nextID[]],
                Cell[tutorialURI, "Categorization", CellLabel -> "URI", CellID -> nextID[]]
              },
              Closed
            ]
          ],
          Cell[
            CellGroupData[
              {
                Cell["Keywords", "KeywordsSection", CellID -> nextID[]],
                Cell["black hole physics, general relativity, Schwarzschild metric, Kerr metric, gravitational lensing, accretion disk, gravitational waves, EventHorizonLink", "Keywords", CellID -> nextID[]]
              },
              Closed
            ]
          ]
        },
        Open
      ]
    ]
  },
  Saveable -> True,
  StyleDefinitions -> FrontEnd`FileName[{"Wolfram"}, "TechNotePageStylesExt.nb", CharacterEncoding -> "UTF-8"],
  TaggingRules -> <|
    "Paclet" -> pacletName,
    "Metadata" -> <|
      "context" -> contextName,
      "uri" -> tutorialURI,
      "type" -> "Tutorial",
      "title" -> tutorialTitle,
      "paclet" -> pacletName
    |>
  |>
];

Export[FileNameJoin[{tutorialDir, tutorialSlug <> ".nb"}], tutorialNB];
Print["Generated tutorial page: ", tutorialSlug, ".nb"];
Print["Documentation generation complete."];
