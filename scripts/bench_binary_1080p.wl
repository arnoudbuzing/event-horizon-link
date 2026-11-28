(* ::Package:: *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

t0 = AbsoluteTime[];
img = BinaryBlackHoleRender[
  ImageSize -> {1920, 1080},
  "Mass1" -> 1.0,
  "Mass2" -> 1.0,
  "Separation" -> 4.6,
  "OrbitalPhase" -> 0.4,
  "CameraDistance" -> 19.0,
  "Inclination" -> 14.0,
  "AccretionDisk" -> True
];
t1 = AbsoluteTime[];
Export[FileNameJoin[{Directory[], "build", "bench_binary_1080p.png"}], img];
t2 = AbsoluteTime[];
Print["Render 1920x1080: ", Round[t1 - t0, 0.01], " s"];
Print["Export PNG: ", Round[t2 - t1, 0.01], " s"];
Print["Total per frame: ", Round[t2 - t0, 0.01], " s"];
