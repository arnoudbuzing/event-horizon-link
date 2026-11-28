(* ::Package:: *)

(* Renders a 30-second 1080p (1920x1080 @ 24 fps, 720 frames) seamless looping video
   of orbiting binary black holes (Majumdar-Papapetrou exact raytracer) and pipes
   raw RGB24 frames directly to ffmpeg for high-quality H.264 MP4 encoding.

   Usage:
     Full render:
       /Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/render_binary_1080p.wl
     Keyframe preview + pipe test:
       /Applications/Wolfram/15.0/Wolfram.app/Contents/MacOS/wolfram -script scripts/render_binary_1080p.wl --preview
*)

PacletDirectoryLoad[FileNameJoin[{Directory[], "EventHorizonLink"}]];
Needs["ArnoudBuzing`EventHorizonLink`"];

previewMode = MemberQ[$CommandLine, "--preview"];

imgW = 1920;
imgH = 1080;
fps = 24;
nFrames = If[previewMode, 4, 720]; (* 720 frames = 30.0 s at 24 fps *)

outDir = FileNameJoin[{Directory[], "web", "videos"}];
If[!DirectoryQ[outDir], CreateDirectory[outDir]];

outFile = If[previewMode,
  FileNameJoin[{Directory[], "build", "binary_1080p_pipe_test.mp4"}],
  FileNameJoin[{outDir, "binary_black_hole_orbit_1080p.mp4"}]
];

(* Seamless 30-second choreography:
   - 4 full orbits (7.5 s per orbit)
   - Inclination sweeps smoothly 5 deg -> 27 deg -> 5 deg
   - Camera distance breathes smoothly 22.0 M -> 17.0 M -> 22.0 M *)
renderFrame[k_Integer, n_Integer] := Module[
  {u, orbitPhase, inc, camDist},
  u = 2.0 * Pi * (k - 1) / n;
  orbitPhase = 4.0 * u;
  inc = 16.0 - 11.0 * Cos[u];
  camDist = 19.5 + 2.5 * Cos[u];
  BinaryBlackHoleRender[
    ImageSize -> {imgW, imgH},
    "Mass1" -> 1.0,
    "Mass2" -> 1.0,
    "Separation" -> 4.6,
    "OrbitalPhase" -> orbitPhase,
    "CameraDistance" -> camDist,
    "Inclination" -> inc,
    "AccretionDisk" -> True
  ]
];

If[previewMode,
  Print["Rendering 2 keyframe previews (low-inclination & high-inclination)..."];
  Export[FileNameJoin[{Directory[], "build", "binary_1080p_key1.png"}], renderFrame[1, 720]];
  Export[FileNameJoin[{Directory[], "build", "binary_1080p_key2.png"}], renderFrame[361, 720]];
  Print["Keyframes exported."];
];

ffmpegCmd = StringTemplate[
  "!/opt/homebrew/bin/ffmpeg -y -loglevel error -f rawvideo -pix_fmt rgb24 -s `1`x`2` -r `3` -i - -c:v libx264 -pix_fmt yuv420p -crf 18 -preset medium -movflags +faststart \"`4`\""
][imgW, imgH, fps, outFile];

Print["Starting 1080p render (", nFrames, " frames -> ", outFile, ")..."];
stream = OpenWrite[ffmpegCmd, BinaryFormat -> True];
If[stream === $Failed,
  Print["ERROR: Failed to open ffmpeg pipe."];
  Exit[1];
];

t0 = AbsoluteTime[];
Do[
  Module[{img, bytes, elapsed, rate, eta},
    img = renderFrame[k, nFrames];
    bytes = ByteArray[Flatten[ImageData[img, "Byte"]]];
    BinaryWrite[stream, bytes];
    If[previewMode || Mod[k, 24] == 0 || k == nFrames,
      elapsed = AbsoluteTime[] - t0;
      rate = elapsed / k;
      eta = rate * (nFrames - k);
      Print[
        "Frame ", k, "/", nFrames,
        " (", Round[100.0 * k / nFrames, 0.1], "%) | ",
        "elapsed ", Round[elapsed, 0.1], " s | ",
        Round[rate, 0.01], " s/frame | ",
        "ETA ", Round[eta / 60.0, 0.1], " min"
      ];
    ];
  ],
  {k, 1, nFrames}
];

Close[stream];
Print["Finished! Total time: ", Round[AbsoluteTime[] - t0, 0.1], " s -> ", outFile];
