(* ::Package:: *)

PacletDirectoryLoad["D:/m/Taggar"]
<<Taggar`TOON`


(* ::Text:: *)
(*Spec-compliance fixtures:*)


ClearAll[normaliseOptions, test, runFixture];


normaliseOptions[opts_Association] :=
	Association @ KeyValueMap[
		Function[{k, v},
			Switch[k, 
				"indent", "Indent", 
				"delimiter", "Delimiter",
				"keyFolding", "KeyFolding", 
				"flattenDepth", "FlattenDepth",
				"strict", "Strict",
				"expandPaths", "ExpandPaths",
				_, k] -> Switch[v, 
					"safe", "Safe", 
					"off", "Off", 
					"on", "On",
					_, v]],
			opts]

test[test_, f_] := Module[{opts, rules, out, expected, pass},
    opts = normaliseOptions @ Lookup[test, "options", <||>];
	rules = Sequence @@ Normal[opts];
	out = f[test["input"], rules];
    expected = test["expected"];
    pass = StringTrim[out] === StringTrim[expected];

    <|"Pass" -> pass, "Name" -> test["name"], "Expected" -> expected, "Received" -> out|>
]

runFixture[fixture_, f_] := test[#, f] & /@ Import[fixture, "RawJSON"]["tests"]


encode = FileNames[All, NotebookDirectory[] <> "fixtures/encode"];
decode = FileNames[All, NotebookDirectory[] <> "fixtures/decode"];


res = Function[{fix}, runFixture[fix, ToTOON]] /@ encode // Flatten;


res[[All, 1]] // Total


testDecode[test_, f_] := Module[{opts, rules, out, expected, pass},
	opts = normaliseOptions @ Lookup[test, "options", <||>];
	rules = Sequence @@ Normal[opts];

	out = Quiet @ f[test["input"], rules];
	expected = test["expected"];
	
	pass = Which[

		expected === "error" && out === $Failed, True,
		True, out === expected
	];

	<|"Pass" -> pass, "Name" -> test["name"], "Expected" -> expected, "Received" -> out|>
]

runDecodeFixture[fixture_, f_] := testDecode[#, f] & /@ Import[fixture, "RawJSON"]["tests"]


resDecode = Function[{fix}, runDecodeFixture[fix, FromTOON]] /@ decode // Flatten;


resDecode[[All, 1]] // Total


Select[resDecode, !#["Pass"] &]//Dataset


(* ::Text:: *)
(*ToTOON:*)


t = TestReport[NotebookDirectory[] <> "ToTOON.wlt"]
TabView[Column /@ t["ResultsByOutcome"]]


Trace @ ToTOON[{}]

