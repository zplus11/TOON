(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


encode[expr_, opts_Association] :=
	Module[{norm},
		norm = normalise[expr];
		Reap[
			encodeValue[norm, opts, 0, None],
			"lines"
		][[2, 1]] // StringRiffle[#, "\n"] &
	]


indent[n_] := StringRepeat["  ", Max[n, 0]]
sowLine[s_, i_] := Sow[indent[i] <> s, "lines"]


(* ::Text:: *)
(*Encoding primitives:*)


encodeValue[expr_?primitiveQ, opts_, i_, _] :=
	sowLine[encodePrimitive[expr, opts], i]

encodePrimitive[expr_, opts_] :=
	Which[
		expr === Null,
			literalNull,
		BooleanQ[expr],
			If[expr, literalTrue, literalFalse],
		IntegerQ[expr],
			ToString[expr, InputForm],
		MatchQ[expr, _Real],
			Module[
				{s, dec},
				s = ToString[expr, InputForm];
				If[StringContainsQ[s, {"*^", "e", "E"}],
					dec = FromDigits @@ RealDigits[expr];
						StringTrim[ToString[dec, InputForm], "." ~~ EndOfString],
					s]
			],
		StringQ[expr],
			With[
				{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[safeUnquotedQ[expr, d], expr, escapeString[expr]]],
		True,
			ToString[expr, InputForm]
	]


(* ::Section:: *)
(*Package Footer*)


End[];
