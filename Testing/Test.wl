(* ::Package:: *)

(* Resolve directory whether run via Notebook or wolframscript CLI *)
testDir = If[StringQ[$InputFileName] && $InputFileName =!= "",
	DirectoryName[$InputFileName],
	NotebookDirectory[]];
pacletDir = DirectoryName[testDir];

PacletDirectoryLoad[pacletDir];
Needs["Taggar`TOON`"];


(* ::Text:: *)
(*Spec-compliance fixtures:*)


ClearAll[normaliseOptions, testEncode, testDecode, runFixture];


normaliseOptions[opts_Association] :=
	Association @ KeyValueMap[
		Function[{k, v},
			Switch[k,
				"indentSize", "Indent",
				"indent", "Indent",
				"delimiter", "Delimiter",
				"strict", "Strict",
				_, k] -> v],
		opts]


testEncode[t_, f_] := Module[{opts, rules, out, expected, pass},
	opts = normaliseOptions @ Lookup[t, "options", <||>];
	rules = Sequence @@ Normal[opts];
	If[TrueQ @ t["shouldError"],
		out = Quiet @ Check[f[t["input"], rules], $Failed];
		pass = (out === $Failed);
		<|"Pass" -> pass, "Name" -> t["name"], "Input" -> t["input"], "Expected" -> "ERROR", "Received" -> out|>,
		out = Quiet @ f[t["input"], rules];
		expected = t["expected"];
		pass = (out === expected);
		<|"Pass" -> pass, "Name" -> t["name"], "Input" -> t["input"], "Expected" -> expected, "Received" -> out|>
	]
]


testDecode[t_, f_] := Module[{opts, rules, out, expected, pass},
	opts = normaliseOptions @ Lookup[t, "options", <||>];
	rules = Sequence @@ Normal[opts];
	If[TrueQ @ t["shouldError"],
		out = Quiet @ Check[f[t["input"], rules], $Failed];
		pass = (out === $Failed);
		<|"Pass" -> pass, "Name" -> t["name"], "Input" -> t["input"], "Expected" -> "ERROR", "Received" -> out|>,
		out = Quiet @ f[t["input"], rules];
		expected = t["expected"];
		pass = (out === expected);
		<|"Pass" -> pass, "Name" -> t["name"], "Input" -> t["input"], "Expected" -> expected, "Received" -> out|>
	]
]


runFixture[fixture_, f_, runner_] :=
	runner[#, f] & /@ Import[fixture, "RawJSON"]["tests"]


encodeFiles = Sort @ FileNames["*.json", FileNameJoin[{testDir, "fixtures", "encode"}]];
decodeFiles = Sort @ FileNames["*.json", FileNameJoin[{testDir, "fixtures", "decode"}]];


resEncode = Flatten[runFixture[#, ToTOON, testEncode] & /@ encodeFiles];
resDecode = Flatten[runFixture[#, FromTOON, testDecode] & /@ decodeFiles];


encPass = Count[resEncode, KeyValuePattern["Pass" -> True]];
decPass = Count[resDecode, KeyValuePattern["Pass" -> True]];


Print["Encode fixtures: ", encPass, "/", Length[resEncode]];
Print["Decode fixtures: ", decPass, "/", Length[resDecode]];


If[encPass < Length[resEncode],
	Print["Failed encode tests:"];
	Scan[Print["  - ", #["Name"], " | exp: ", InputForm[#["Expected"]], " | got: ", InputForm[#["Received"]]] &,
		Select[resEncode, !#["Pass"] &]]];


If[decPass < Length[resDecode],
	Print["Failed decode tests:"];
	Scan[Print["  - ", #["Name"], " | exp: ", InputForm[#["Expected"]], " | got: ", InputForm[#["Received"]]] &,
		Select[resDecode, !#["Pass"] &]]];


(* ::Text:: *)
(*WL Unit Tests (.wlt):*)


Do[
	With[{report = TestReport[FileNameJoin[{testDir, wlt}]]},
		Print[wlt, ": ", report["TestsSucceededCount"], "/", report["TestsSucceededCount"] + report["TestsFailedCount"]];
		If[!report["AllTestsSucceeded"],
			Print["  Failed indices: ", report["TestsFailedIndices"]]]],
	{wlt, {"ToTOON.wlt", "FromTOON.wlt"}}];



