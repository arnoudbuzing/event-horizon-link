(* ::Package:: *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

format[outcome_String] := Switch[
  outcome,
  "Success", "\[Checkmark]",
  "Failure", "\[Cross]",
  _, "!"
];

files = If[
  Length[$CommandLine] > 3 && StringEndsQ[Last[$CommandLine], ".wlt"],
  {Last[$CommandLine]},
  Sort[FileNames["*.wlt", "tests", Infinity]]
];

report = TestReport[
  files,
  HandlerFunctions -> <|
    "ReportStarted" -> Function[r, Print["Starting test report: " <> r["EventID"]]],
    "ReportCompleted" -> Function[r, Print["Test report completed: " <> r["EventID"]]],
    "FileStarted" -> Function[tf, Print["Starting test file: " <> tf["TestFileName"]]],
    "FileCompleted" -> Function[tf, Print["File completed: " <> tf["EventID"]]],
    "TestEvaluated" -> Function[t, Module[{obj = t["TestObject"]},
      Print["[" <> format[obj["Outcome"]] <> "] " <> ToString[obj["TestID"]]];
    ]]
  |>
];

Print["Succeeded: ", report["TestsSucceededCount"], " / ", report["TestsSucceededCount"] + report["TestsFailedCount"]];
If[report["TestsFailedCount"] > 0,
  Print["FAILED TESTS: ", report["TestsFailedCount"]];
  Exit[1]
];
