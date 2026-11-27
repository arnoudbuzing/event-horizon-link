(* ::Package:: *)

(* Builds the EventHorizonLink .paclet archive with compiled documentation *)

Needs["PacletTools`"];
Needs["DocumentationBuild`"];

pacletDir = FileNameJoin[{Directory[], "EventHorizonLink"}];
buildDir = FileNameJoin[{Directory[], "build"}];
pacletBuildDir = FileNameJoin[{pacletDir, "build"}];

(* Clean stale build caches so edited notebooks are never skipped *)
staleDir = FileNameJoin[{buildDir, "ArnoudBuzing__EventHorizonLink"}];
If[DirectoryQ[staleDir], DeleteDirectory[staleDir, DeleteContents -> True]];
If[DirectoryQ[pacletBuildDir], DeleteDirectory[pacletBuildDir, DeleteContents -> True]];
If[!DirectoryQ[buildDir], CreateDirectory[buildDir]];

Print["Building EventHorizonLink paclet..."];
res = Block[
  {DocumentationBuild`Internal`InternalAssetsDirectory = Function[None]},
  PacletBuild[pacletDir, buildDir]
];

Print["PacletBuild result: ", res];

If[FailureQ[res],
  Print["ERROR: PacletBuild failed."];
  Exit[1]
];

archive = res["PacletArchive"];
Print["Built archive: ", archive];

(* Copy archive into EventHorizonLink/build/ for ResourceDefinition.nb reference *)
If[StringQ[archive] && FileExistsQ[archive],
  CreateDirectory[pacletBuildDir];
  CopyFile[archive, FileNameJoin[{pacletBuildDir, FileNameTake[archive]}], OverwriteTarget -> True];
  Print["Copied archive to ", FileNameJoin[{pacletBuildDir, FileNameTake[archive]}]];
];
