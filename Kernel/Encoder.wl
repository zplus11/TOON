(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


(* ::Text:: *)
(*Main dispatcher:*)


encode[expr_, opts_Association] :=
	Module[
		{norm},
		
		Block[
			{$ToTOONOptions = opts},
			
			norm = normalise[expr];
			(* encodeValue classifies into a plethora of functions
			based on the type of expressions, and each of the sub-functions
			Sow lines. These lines are then reaped at the end *)
			Reap[encodeValue[norm, opts, 0, None],
				"lines"][[2, 1]] // StringRiffle[#, "\n"] &]]


indent[n_] :=
	StringRepeat[
		StringRepeat[space,
			Lookup[$ToTOONOptions, "Indent", 2]],
		Max[n, 0]]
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
				{r},
				r = Round[expr];
				If[expr == r, ToString[r], ToString[expr, InputForm]]],
		StringQ[expr],
			With[
				{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[safeUnquotedQ[expr, d], expr, escapeString[expr]]],
		MatchQ[expr, _Complex],
			escapeString[ToString[Re @ expr, InputForm] <>
				If[Im @ expr >= 0, "+", ""] <>
				ToString[Im @ expr, InputForm] <> "i"],
		True,
			ToString[expr, InputForm]
	]


(* ::Text:: *)
(*Objects:*)


encodeValue[expr_Association /; expr === <||>, opts_, i_, key_] :=
	If[key === None,
		sowLine["", i],
		sowLine[encodeKey[key] <> ":", i]]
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
			arrayObjectsQ[expr],
				encodeArrayObjects[expr, opts, i, key],
			True, (* this will further classify *)
				encodeMixedArray[expr, opts, i, key]]]


encodeArrayPrimitives[arr_, opts_, i_, key_] :=
	Module[
		{joined, header, delimiter},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		joined = StringRiffle[encodePrimitive[#, opts] & /@ arr,
			delimiter];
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
					{vals, joined, delimiter},
					
					delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
					vals = encodePrimitive[#, opts] & /@ #;
					joined = StringRiffle[vals, delimiter];
					sowLine[listItemPrefix <>
						"[" <> ToString@Length[#] <> "]:" <>
						If[joined === "", "", " " <> joined],
						i + 1]],
				(* else, nested array, repeat *)
				encodeValue[#, opts, i + 1, None]] &,
		arr]]


encodeArrayObjects[arr_, opts_, i_, key_] :=
	Module[
		{fields, header, delimiter},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		fields = detectTabularHeader[arr, delimiter];
		
		If[fields === None, (* unequal headers *)
			Return @ encodeMixedArray[arr, opts, i, key]];
		
		(* build header *)
		header = If[key === None,
			"[" <> ToString @ Length[arr] <> "]{" <> StringRiffle[fields, delimiter] <> "}:",
			encodeKey[key] <> "[" <> ToString @ Length[arr] <> "]{" <>
			StringRiffle[fields, delimiter] <> "}:"];
		sowLine[header, i];
		
		(* build rows *)
		Scan[sowLine[StringRiffle[
					encodePrimitive[#, opts] & /@ Lookup[#, fields],
						delimiter],
				i + 1] &,
			arr]]


encodeMixedArray[arr_, opts_, i_, key_] :=
	Module[
		{delimiter, header, tabularFields, joined},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = encodeHeader[key, Length[arr]];
		sowLine[header, i];
		
		Scan[
			Which[
				primitiveQ[#],
					sowLine[listItemPrefix <> encodePrimitive[#, opts], i + 1],
				objectQ[#],
					encodeObjectAsListItem[#, opts, i + 1],
				arrayQ[#],
					If[arrayPrimitivesQ[#],
						joined = StringRiffle[encodePrimitive[#, opts] & /@ #, delimiter];
						sowLine[
							listItemPrefix <> "[" <> ToString@Length[#] <> "]:" <>
								If[joined === "", "", " " <> joined],
							i + 1],
						(* non-inline array *)
						tabularFields = If[arrayObjectsQ[#],
							detectTabularHeader[#, delimiter],
							None];
						sowLine[listItemPrefix <> If[tabularFields === None,
								"[" <> ToString@Length[#] <> "]:",
								"[" <> ToString@Length[#] <> "]{" <>
								StringRiffle[tabularFields, delimiter] <> "}:"],
							i + 1];
						If[tabularFields === None,
							encodeArrayContent[#, opts, i + 2],
							encodeTabularRows[#, opts, i + 2, tabularFields]]]] &,
			arr]]


encodeTabularRows[arr_, opts_, i_, fields_] :=
	Scan[sowLine[StringRiffle[
				encodePrimitive[#, opts] & /@ Lookup[#, fields],
				Lookup[opts, "Delimiter", defaultDelimiter]],
			i] &,
		arr]


encodeObjectAsListItem[obj_, opts_, i_] :=
	Module[
		{pairs, firstKey, firstVal, delimiter, joined, tabularFields},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		pairs = Normal[obj];
		
		If[pairs === {},
			sowLine[listItemPrefix, i]; Return[]];
		
		firstKey = First @ Keys[obj];
		firstVal = obj[firstKey];
		
		Which[
			primitiveQ[firstVal],
				sowLine[listItemPrefix <> encodeKey[firstKey] <> ": " <>
						encodePrimitive[firstVal, opts],
					i],
			arrayQ[firstVal],
				If[arrayPrimitivesQ[firstVal],
					joined = StringRiffle[encodePrimitive[#, opts] & /@ firstVal,
						delimiter];
					sowLine[listItemPrefix <> encodeKey[firstKey] <> "[" <>
							ToString@Length[firstVal] <> "]:" <> If[joined === "", "", " " <> joined],
						i],
					tabularFields = If[arrayObjectsQ[firstVal],
						detectTabularHeader[firstVal, delimiter], None];
					sowLine[listItemPrefix <> encodeKey[firstKey] <> "[" <>
							ToString@Length[firstVal] <> "]" <> If[tabularFields === None, ":",
								"{" <> StringRiffle[tabularFields, delimiter] <> "}:"],
						i];
					encodeArrayContent[firstVal, opts, i + 1]],
			True,
				sowLine[listItemPrefix, i];
				encodeKeyValuePair[firstKey, firstVal, opts, i + 1]];
			
		Scan[
			encodeKeyValuePair[#[[1]], #[[2]], opts, i + 1] &,
			Rest[pairs]]]


(* ::Section:: *)
(*Package Footer*)


End[];
