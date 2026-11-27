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

If[!DirectoryQ[refDir], CreateDirectory[refDir]];
If[!DirectoryQ[guideDir], CreateDirectory[guideDir]];

idCounter = 100000;
nextID[] := (idCounter += 17; idCounter);

(* Helper constructors for canonical InlineFormula & Links *)
sysLink[sym_String] := ButtonBox[sym, BaseStyle -> "Link"];
pacLink[sym_String] := ButtonBox[sym, BaseStyle -> "Link", ButtonData -> "paclet:" <> pacletName <> "/ref/" <> sym];
guideLink[label_String] := ButtonBox[label, BaseStyle -> "Link", ButtonData -> "paclet:" <> pacletName <> "/guide/" <> pacletShort];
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
      "returns the version integer reported by the native Rust LibraryLink engine."
    }
  },
  "Notes" -> {
    makeNoteCell[{"Returns an integer encoding the native Rust library version (for example, ", inline["100"], " for version 1.0.0)."}],
    makeNoteCell[{"If the native library cannot be located for the current ", inline[sysLink["$SystemID"]], ", a message is issued and ", inline[sysLink["$Failed"]], " is returned."}]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Load the paclet and verify that the native Rust library is active:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "EventHorizonLibraryVersion[]"}
    }],
  "SeeAlso" -> {"BlackHoleProperties", "BlackHoleRender", "TraceNullGeodesic", "sys:LibraryFunctionLoad"}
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
    }
  },
  "Notes" -> {
    makeNoteCell[{"All quantities are computed in geometric units (", inline[RowBox[{"G", " ", "=", " ", RowBox[{"c", " ", "=", " ", "1"}]}]], ") inside the Rust engine."}],
    makeNoteCell[{"The returned ", inline[sysLink["Association"]], " includes outer and inner horizon radii, equatorial ergosphere radius, prograde and retrograde photon orbits, prograde and retrograde innermost stable circular orbits, and the critical impact parameter."}],
    makeNoteCell[{"For a non-rotating Schwarzschild black hole (", inline[RowBox[{ti["a"], " ", "=", " ", "0"}]], "), the outer horizon is ", inline[RowBox[{"2", " ", ti["m"]}]], ", the photon sphere is ", inline[RowBox[{"3", " ", ti["m"]}]], ", and the innermost stable circular orbit is ", inline[RowBox[{"6", " ", ti["m"]}]], "."}]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Compute characteristic radii for a unit-mass Schwarzschild black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleProperties[1.0]"},
      {"Delimiter"},
      {"Text", {"Compare with a rapidly spinning Kerr black hole (", inline[RowBox[{ti["a"], " ", "=", " ", "0.98"}]], "):"}},
      {"Code", "BlackHoleProperties[1.0, 0.98]"}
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
    makeNoteCell[{"Uses an adaptive fourth-order Runge-Kutta integrator in Rust to solve the exact Schwarzschild null geodesic equation in the equatorial plane."}],
    makeNoteCell[{"Rays with ", inline[RowBox[{RowBox[{sysLink["Abs"], "[", ti["b"], "]"}], " ", "<", " ", RowBox[{"3", " ", RowBox[{sysLink["Sqrt"], "[", "3", "]"}], " ", ti["m"]}]}]], " plunge into the event horizon at ", inline[RowBox[{"r", " ", "=", " ", RowBox[{"2", " ", ti["m"]}]}]], "; rays above the critical impact parameter are deflected and escape."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {"\"StartX\"", "30.0", {"initial horizontal distance ", inline[RowBox[{"-", ti["x"]}]], " where the ray is launched"}},
      {"\"MaxSteps\"", "2500", "maximum number of adaptive integration steps"},
      {"\"StepSize\"", "0.2", "base step size scaled adaptively by radial distance"}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Trace a captured light ray (", inline[RowBox[{ti["b"], " ", "=", " ", "4.0"}]], ") and an escaping lensed ray (", inline[RowBox[{ti["b"], " ", "=", " ", "7.0"}]], "):"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "ptsCaptured = TraceNullGeodesic[1.0, 4.0]; Last[ptsCaptured]"},
      {"Code", "ptsEscaped = TraceNullGeodesic[1.0, 7.0]; Last[ptsEscaped]"}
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
    makeNoteCell[{"Captured rays below the critical impact parameter are drawn in orange; deflected escaping rays are drawn in cyan."}],
    makeNoteCell[{"The plot overlays the event horizon disk, the dashed photon sphere circle, and the dotted innermost stable circular orbit circle."}],
    makeNoteCell[{"Accepts all options of ", inline[pacLink["TraceNullGeodesic"]], " together with ", inline[sysLink["ImageSize"]], ", ", inline[sysLink["PlotRange"]], ", and ", inline[sysLink["Background"]], "."}]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Visualize a bundle of Schwarzschild null geodesics:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleGeodesicPlot[1.0, ImageSize -> 420]"}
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
    makeNoteCell[{"Raytracing runs in parallel across CPU cores in the native Rust engine using Mino-time Hamiltonian integration for Kerr spacetime and exact Cartesian geodesic integration for Schwarzschild spacetime."}],
    makeNoteCell[{"Includes gravitational lensing, secondary photon-ring emission, relativistic Doppler beaming, gravitational redshift, and a procedural background starfield."}],
    makeNoteCell[{"The following options can be given:"}],
    makeOptionTable[{
      {sysLink["ImageSize"], RowBox[{"{", RowBox[{"640", ",", " ", "360"}], "}"}], "output image resolution in pixels"},
      {"\"Mass\"", "1.0", "black hole mass in geometric units"},
      {"\"Spin\"", "0.0", {"dimensionless Kerr spin parameter in ", inline[RowBox[{"(", RowBox[{"-1", ",", " ", "1"}], ")"}]]}},
      {"\"Metric\"", sysLink["Automatic"], {"spacetime solver (", inline["\"Kerr\""], " or ", inline["\"Schwarzschild\""], ")"}},
      {"\"CameraDistance\"", "18.0", "observer Boyer-Lindquist radial coordinate"},
      {"\"Inclination\"", "14.0", "observer elevation angle above the equatorial plane in degrees"},
      {"\"DiskInnerRadius\"", sysLink["Automatic"], "inner accretion disk radius (defaults to the spin-dependent innermost stable circular orbit)"},
      {"\"DiskOuterRadius\"", "16.0", "outer accretion disk radius"},
      {"\"FieldOfView\"", "45.0", "vertical camera field of view in degrees"},
      {"\"AccretionDisk\"", sysLink["True"], "whether to render the relativistic accretion disk"},
      {"\"BackgroundImage\"", sysLink["None"], {"optional equirectangular ", inline[sysLink["Image"]], " skybox to gravitationally lens behind the black hole"}}
    }]
  },
  "Examples" -> makeExampleCells[{
      {"Text", {"Render a non-rotating Schwarzschild black hole:"}},
      {"Code", "Needs[\"ArnoudBuzing`EventHorizonLink`\"]"},
      {"Code", "BlackHoleRender[ImageSize -> {320, 180}]"},
      {"Delimiter"},
      {"Text", {"Render a rapidly rotating Kerr black hole showing the flattened D-shaped shadow and Doppler beaming:"}},
      {"Code", "BlackHoleRender[ImageSize -> {320, 180}, \"Spin\" -> 0.98, \"Inclination\" -> 12.0, \"CameraDistance\" -> 16.0]"},
      {"Delimiter"},
      {"Text", {"Gravitationally lens a custom equirectangular skybox into an Einstein ring with the accretion disk disabled:"}},
      {"Code", "sky = Rasterize[Graphics[{{RGBColor[0.04, 0.06, 0.14], Rectangle[{0, 0}, {360, 180}]}, {RGBColor[0.35, 0.65, 0.95, 0.6], Table[Line[{{x, 0}, {x, 180}}], {x, 0, 360, 20}], Table[Line[{{0, y}, {360, y}}], {y, 20, 160, 20}]}, {RGBColor[1.0, 0.8, 0.35], Disk[{180, 90}, 8]}}, PlotRange -> {{0, 360}, {0, 180}}, PlotRangePadding -> 0, ImagePadding -> 0, AspectRatio -> 1/2], RasterSize -> {512, 256}]; BlackHoleRender[ImageSize -> {320, 180}, \"Inclination\" -> 0.0, \"AccretionDisk\" -> False, \"BackgroundImage\" -> sky]"}
    }],
  "SeeAlso" -> {"BlackHoleProperties", "BlackHoleGeodesicPlot", "TraceNullGeodesic", "sys:Image"}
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
              " paclet couples a multithreaded Rust ",
              inline[sysLink["LibraryLink"]],
              " engine with the Wolfram Language for simulating and visualizing Schwarzschild and rotating Kerr black holes."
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
                    " \[LongDash] raytrace Schwarzschild and rotating Kerr black holes with Doppler-beamed accretion disks"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["BlackHoleGeodesicPlot"]], "InlineGuideFunction"],
                    " \[LongDash] plot gravitationally lensed null geodesic bundles around an event horizon"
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
                    Cell[BoxData[pacLink["TraceNullGeodesic"]], "InlineGuideFunction"],
                    " \[LongDash] integrate individual equatorial Schwarzschild null geodesics in Rust"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ],
                Cell[
                  TextData[{
                    Cell[BoxData[pacLink["EventHorizonLibraryVersion"]], "InlineGuideFunction"],
                    " \[LongDash] verify the loaded native Rust library version"
                  }],
                  "GuideText",
                  CellID -> nextID[]
                ]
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
Print["Documentation generation complete."];
