(* ::Package:: *)

Print["Checking PacletFindRemote with UpdatePacletSites -> True..."];
res = PacletFindRemote["ArnoudBuzing/EventHorizonLink", UpdatePacletSites -> True];
Print["PacletFindRemote (updated): ", res];

ro = ResourceObject["ArnoudBuzing/EventHorizonLink"];
Print["ResourceObject Version: ", ro["Version"]];
Print["AllProperties keys: ", Keys[ro["AllProperties"]]];
Print["PacletObject: ", ro["PacletObject"]];
Print["CloudObject: ", ro["CloudObject"]];
Print["Origin: ", ro["Origin"]];
Print["ContentElements: ", ro["ContentElements"]];
Print["ResourceLocations: ", ro["ResourceLocations"]];
Print["PacletFile: ", ro["PacletFile"]];
