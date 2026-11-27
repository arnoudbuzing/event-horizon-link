(* ::Package:: *)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

geoPlot = BlackHoleGeodesicPlot[1.0, ImageSize -> 720];
outPath = FileNameJoin[{Directory[], "images", "geodesic_plot.png"}];
Export[outPath, geoPlot, ImageResolution -> 144];
Print["Regenerated: ", outPath];
