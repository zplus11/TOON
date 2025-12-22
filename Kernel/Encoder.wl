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


(* ::Text:: *)
(*Objects:*)


encodeValue[expr_?objectQ, opts_, i_, key_] :=
	Module[
		{},
		
		If[key =!= None, sowLine[encodeKey[key] <> ":", i]];
		
		Scan[
			encodeKeyValuePair[#[[1]], #[[2]], opts,
				If[key === None, i, i + 1]] &,
			Normal[expr]]]


(* ::Text:: *)
(*Arrays:*)


encodeValue[expr_?arrayQ, opts_, i_, key_] :=
	Module[
		{n = Length[expr], next = If[key === None, i, i + 1]},
		
		If[n == 0,
			sowLine[If[key === None, "[0]:", encodeKey[key] <> "[0]:"], i];
			Return[]];
	
		Which[
			arrayPrimitivesQ[expr],
				encodeArrayPrimitives[expr, opts, i, key],
			arrayArraysQ[expr],
				encodeArrayArrays[expr, opts, i, key],
			arrayObjectsQ[expr], (* this will further classify *)
				encodeArrayObjects[expr, opts, i, key],
			True, (* this will probably further classify, too *)
				encodeMixedArray[expr, opts, i, key]]]


encodeHeader[key_, n_] :=
	If[key === None,
		"[" <> ToString@n <> "]:",
		encodeKey[key] <> "[" <> ToString@n <> "]:"]


encodeArrayPrimitives[arr_, opts_, i_, key_] :=
	Module[
		{joined, header},
		
		joined = StringRiffle[encodePrimitive[#, opts] & /@ arr,
			defaultDelimiter];
		header = encodeHeader[key, Length[arr]];
		sowLine[header <> " " <> joined, i]
	]


encodeArrayArrays[arr_, opts_, i_, key_] :=
	Module[
		{header},
		
		header = encodeHeader[key, Length[arr]];
		sowLine[header, i];
		
		Scan[
			If[AllTrue[#, primitiveQ], (* array of primitives *)
				Module[
					{vals, joined},
					
					vals = encodePrimitive[#, opts] & /@ #;
					joined = StringRiffle[vals, defaultDelimiter];
					sowLine[listItemMarker <>
						"[" <> ToString@Length[#] <> "]:" <>
						If[joined === "", "", " " <> joined],
						i + 1]],
				(* else, nested array, repeat *)
				encodeValue[#, opts, i + 1, None]] &,
		arr]]


(* ::Section:: *)
(*Package Footer*)


End[];
