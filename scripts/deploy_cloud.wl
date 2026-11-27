(* ::Package:: *)

(* Deploys web/index.html and web/videos/*.mp4 to public Wolfram Cloud at:
   https://www.wolframcloud.com/obj/arnoudbuzing/event-horizon-link/ *)

$CloudBase = "https://www.wolframcloud.com/";
CloudConnect[];
Print["Connected to: ", $CloudBase, " as ", $WolframID];

slug = "event-horizon-link";
webDir = FileNameJoin[{Directory[], "web"}];
onlyNames = If[Length[$CommandLine] > 3, Drop[$CommandLine, 3], {}];
videoFiles = Sort[FileNames["*.mp4", FileNameJoin[{webDir, "videos"}]]];
If[Length[onlyNames] > 0,
  videoFiles = Select[videoFiles, MemberQ[onlyNames, FileNameTake[#]] &]
];

If[Length[videoFiles] == 0,
  Print["ERROR: No MP4 files found in ", FileNameJoin[{webDir, "videos"}]];
  Exit[1]
];

deployStatic[localPath_String, cloudRelPath_String] := Module[{co},
  co = CloudObject[cloudRelPath, Permissions -> "Public"];
  CopyFile[localPath, co, OverwriteTarget -> True];
  SetPermissions[co, "Public"];
  Print["Deployed: ", First[co]];
  co
];

Do[
  deployStatic[vf, slug <> "/videos/" <> FileNameTake[vf]],
  {vf, videoFiles}
];

indexCO = deployStatic[FileNameJoin[{webDir, "index.html"}], slug <> "/index.html"];
Print["Gallery live at: ", First[indexCO]];
