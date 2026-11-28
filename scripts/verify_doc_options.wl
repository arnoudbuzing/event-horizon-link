(* ::Package:: *)

(* Verifies that every symbol's reference notebook documents all Options[sym] in its option table *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

refDir = FileNameJoin[{Directory[], "EventHorizonLink", "Documentation", "English", "ReferencePages", "Symbols"}];
syms = Sort[Names["ArnoudBuzing`EventHorizonLink`*"]];

extractName[Cell[BoxData[ButtonBox[name_String, ___]], ___]] := name;
extractName[Cell[BoxData[s_String], ___]] := StringTrim[s, "\""];
extractName[other_] := ToString[other];

missing = {};
Do[
  Module[{s, nbPath, nb, tables, col2, docOpts, opts, optName},
    s = Symbol[symName];
    opts = Options[s];
    If[Length[opts] > 0,
      nbPath = FileNameJoin[{refDir, StringSplit[symName, "`"][[-1]] <> ".nb"}];
      nb = Get[nbPath];
      tables = Cases[nb, Cell[_, "3ColumnTableMod", ___], Infinity];
      col2 = Flatten[Cases[tables, GridBox[rows_List, ___] :> rows[[All, 2]], Infinity]];
      docOpts = extractName /@ col2;
      Do[
        optName = Replace[First[opt], sym_Symbol :> SymbolName[sym]];
        If[!MemberQ[docOpts, optName],
          AppendTo[missing, symName -> optName]
        ],
        {opt, opts}
      ]
    ]
  ],
  {symName, syms}
];

If[Length[missing] > 0,
  Print["ERROR: Missing documented options: ", missing];
  Exit[1],
  Print["Verified 100% option table coverage across all ", Length[syms], " symbols."]
];
