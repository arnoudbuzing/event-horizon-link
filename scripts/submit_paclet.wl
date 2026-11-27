(* ::Package:: *)

(* Submits ArnoudBuzing/EventHorizonLink to the public Wolfram Language Paclet Repository,
   ensuring the PacletBuild-compiled archive (with built Reference.nb docs) is uploaded. *)

Needs["PacletTools`"];
Needs["DocumentationBuild`"];

$CloudBase = "https://www.wolframcloud.com/";
CloudConnect[];
$PublisherID = "ArnoudBuzing";

pacletDir = FileNameJoin[{Directory[], "EventHorizonLink"}];
buildDir = FileNameJoin[{Directory[], "build"}];
defNBFile = FileNameJoin[{pacletDir, "ResourceDefinition.nb"}];
po = PacletObject[File[pacletDir]];
ver = po["Version"];
builtArchive = FileNameJoin[{buildDir, "ArnoudBuzing__EventHorizonLink-" <> ver <> ".paclet"}];

If[!FileExistsQ[builtArchive],
  Print["ERROR: Built archive not found at ", builtArchive, ". Run scripts/build_paclet.wl first."];
  Exit[1]
];

(* Verify the built archive actually contains compiled Reference.nb documentation *)
builtNBText = Import[builtArchive, {"ZIP", "ArnoudBuzing__EventHorizonLink-" <> ver <> "/Documentation/English/ReferencePages/Symbols/BlackHoleGeodesicPlot.nb", "Text"}];
If[!StringContainsQ[builtNBText, "\"Reference.nb\""] || StringContainsQ[builtNBText, "FunctionPageStylesExt.nb"],
  Print["ERROR: Archive does not contain compiled Reference.nb documentation!"];
  Exit[1]
];
Print["Verified compiled Reference.nb documentation inside ", builtArchive];

Print["Connected to: ", $CloudBase, " as ", $WolframID];
Print["Submitting ", po["Name"], " version ", ver, "..."];

subRes = UsingFrontEnd[
  Needs["DefinitionNotebookClient`"];
  Block[{DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
    Module[{nbo, info, ro},
      nbo = DefinitionNotebookClient`OpenTemporaryNotebook[File[defNBFile]];
      info = DefinitionNotebookClient`ScrapeResourceInformation[
        "Paclet", nbo,
        Interactive -> False
      ];
      DefinitionNotebookClient`CloseTemporaryNotebook[nbo];
      (* Remove any unbuilt stray archive that ScrapeResourceInformation may have created in CWD *)
      With[{stray = FileNameJoin[{Directory[], "ArnoudBuzing__EventHorizonLink-" <> ver <> ".paclet"}]},
        If[FileExistsQ[stray] && stray =!= builtArchive, DeleteFile[stray]]
      ];
      (* Override PacletFile, PacletDirectory, HeroImage, and Keywords *)
      With[{heroImg = Import[FileNameJoin[{Directory[], "images", "kerr_spin_098.png"}]]},
        If[!ImageQ[heroImg], Print["ERROR: Hero image failed to load!"]; Exit[1]];
        info = Join[
          info,
          <|
            "PacletFile" -> File[builtArchive],
            "PacletDirectory" -> File[FileNameJoin[{buildDir, "ArnoudBuzing__EventHorizonLink"}]],
            "HeroImage" -> heroImg,
            "Keywords" -> {"black hole", "general relativity", "Kerr metric", "Schwarzschild", "gravitational lensing", "accretion disk", "event horizon"}
          |>
        ];
      ];
      Print["Submitting PacletFile: ", info["PacletFile"]];
      Print["Submitting PacletDirectory: ", info["PacletDirectory"]];
      Print["Submitting HeroImage: ", ImageDimensions[info["HeroImage"]]];
      Print["Submitting Keywords: ", info["Keywords"]];
      ro = ResourceObject[info];
      ResourceSubmit[ro, "Version" -> ver]
    ]
  ]
];

Print["ResourceSubmit result: ", subRes];
If[FailureQ[subRes], Exit[1]];
