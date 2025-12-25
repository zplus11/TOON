(* ::Package:: *)

(* ::Text:: *)
(*Spec-compliance fixtures:*)


ClearAll[normaliseOptions, testTo, testFrom, runFixtureTo, runFixtureFrom];


normaliseOptions[opts_Association] :=
	Association @ KeyValueMap[
		Function[{k, v},
			Switch[k, "indent", "Indent", "delimiter", "Delimiter",
				"keyFolding", "KeyFolding", "flattenDepth", "FlattenDepth",
				_, k] -> Switch[v, "safe", "Safe", "off", "Off", _, v]],
			opts]

testTo[test_] := Module[{opts, rules, out, expected, pass},
    opts = normaliseOptions @ Lookup[test, "options", <||>];
	rules = Sequence @@ Normal[opts];
	out = ToTOON[test["input"], rules];
    expected = test["expected"];
    pass = StringTrim[out] === StringTrim[expected];

    Return@pass
]

testFrom[test_] := Module[{opts, rules, out, expected, pass},
    opts = normaliseOptions @ Lookup[test, "options", <||>];
	rules = Sequence @@ Normal[opts];
	out = #1&[test["input"], rules];
    expected = test["expected"];
    pass = StringTrim[out] === StringTrim[expected];

    Return@pass
]

runFixtureTo[fixture_] := testTo /@ Import[fixture, "RawJSON"]["tests"]
runFixtureFrom[fixture_] := testFrom /@ Import[fixture, "RawJSON"]["tests"]


encode = FileNames[All, NotebookDirectory[] <> "fixtures/encode"];
decode = FileNames[All, NotebookDirectory[] <> "fixtures/decode"];


runFixtureTo /@ encode // Flatten // Total


runFixtureFrom /@ decode // Flatten // Total


(* ::Text:: *)
(*ToTOON:*)


TestReport[NotebookDirectory[] <> "ToTOON.wlt"]
