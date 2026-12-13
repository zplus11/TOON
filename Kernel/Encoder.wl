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
			
			norm = normalise @ expr;
			(* encodeValue classifies into a plethora of functions
			based on the type of expressions, and each of the sub-functions
			Sow lines. These lines are then reaped at the end *)
			Reap[encodeValue[norm, opts, 0, None],
				_][[2, 1]] // StringRiffle[#, newLine] &]]


indent[n_] :=
	StringRepeat[
		StringRepeat[space,
			Lookup[$ToTOONOptions, "Indent", defaultIndentation]],
		Max[n, 0]]
sowLine[s_, i_] := Sow[indent[i] <> s, "lines"]


(* ::Text:: *)
(*Encoding primitives:*)


encodeValue[expr_?primitiveQ, opts_, i_, key_] :=
	sowLine[encodePrimitive[expr, opts, key === None && i === 0], i]

encodePrimitive[expr_, opts_, isRoot_: False] :=
	Which[
		expr === Null,
			literalNull,
		BooleanQ @ expr,
			If[expr, literalTrue, literalFalse],
		IntegerQ @ expr,
			ToString[expr, InputForm],
		MatchQ[expr, _Real],
			formatCanonicalReal[expr],
		StringQ @ expr,
			With[
				{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[safeUnquotedQ[expr, d, isRoot], expr, escapeString[expr]]],
		MatchQ[expr, _Complex], (* special treatment of complex numbers :) *)
			escapeString[ToString[Re @ expr, InputForm] <>
				If[Im @ expr >= 0, plus, emptyString] <>
				ToString[Im @ expr, InputForm] <> iota],
				(* Complex[a, b] -> a+bi *)
		True, (* fallback *)
			ToString[expr, InputForm]
	]


(* §2: Canonical number formatting using InputForm's shortest round-trip digits *)
formatCanonicalReal[x_Real] :=
	Module[{s, parts, mantissa, exp, sign = emptyString, dotPos, intPart, fracPart, digits, shift, pad},
		If[x == 0, Return["0"]];
		s = ToString[x, InputForm];
		(* Strip backtick precision markers if present *)
		s = StringReplace[s, "`" ~~ Shortest[___] ~~ ("*^" | EndOfString) :> If[StringContainsQ[s, "*^"], "*^", ""]];
		If[StringContainsQ[s, "*^"],
			parts = StringSplit[s, "*^"];
			mantissa = parts[[1]];
			exp = If[StringStartsQ[parts[[2]], "-"],
				-FromDigits[StringDrop[parts[[2]], 1]],
				FromDigits[StringTrim[parts[[2]], "+"]]],
			mantissa = s;
			exp = 0];
		If[StringEndsQ[mantissa, dot], mantissa = StringDrop[mantissa, -1]];
		(* Outside [1e-6, 1e21): emit JSON exponent notation with lowercase e and explicit sign *)
		If[Abs[x] < 10.^-6 || Abs[x] >= 10.^21,
			Return[mantissa <> "e" <> If[exp >= 0, plus, emptyString] <> ToString[exp]]];
		(* Inside [1e-6, 1e21): render as plain decimal without exponent *)
		If[exp == 0, Return[mantissa]];
		If[StringStartsQ[mantissa, "-"],
			sign = "-"; mantissa = StringDrop[mantissa, 1]];
		dotPos = StringPosition[mantissa, dot];
		If[dotPos === {},
			intPart = mantissa; fracPart = emptyString,
			intPart = StringTake[mantissa, dotPos[[1, 1]] - 1];
			fracPart = StringDrop[mantissa, dotPos[[1, 1]]]];
		digits = intPart <> fracPart;
		shift = StringLength[intPart] + exp;
		Which[
			shift <= 0,
				pad = StringRepeat["0", -shift];
				sign <> "0." <> pad <> StringTrim[digits, EndOfString ~~ "0"..],
			shift >= StringLength[digits],
				sign <> digits <> StringRepeat["0", shift - StringLength[digits]],
			True,
				intPart = StringTake[digits, shift];
				fracPart = StringTrim[StringDrop[digits, shift], EndOfString ~~ "0"..];
				sign <> intPart <> If[fracPart === emptyString, emptyString, dot <> fracPart]]]


(* ::Text:: *)
(*Objects:*)


(* empty object *)
encodeValue[expr_?objectQ /; expr === <||>, opts_, i_, key_] :=
	If[key === None,
		sowLine[emptyString, i],
		sowLine[encodeKey[key] <> colon, i]]


(* non-empty objects *)
encodeValue[expr_?objectQ, opts_, i_, key_] :=
	Module[
		{delimiter = Lookup[opts, "Delimiter", defaultDelimiter],
		 keyedFields},
		
		(* §9.5: Keyed tabular form at root (key === None && i === 0) or object-field (key =!= None) *)
		If[key =!= None || i === 0,
			keyedFields = detectKeyedTabularHeader[expr];
			If[keyedFields =!= None,
				encodeKeyedObject[expr, keyedFields, opts, i, key];
				Return[]]];

		If[key =!= None,
			sowLine[encodeKey[key] <> colon, i]];

		Scan[
			With[{childKey = #[[1]], childVal = #[[2]]},
				encodeKeyValuePair[childKey, childVal, opts, If[key === None, i, i + 1]]] &,
			Normal @ expr]]


encodeKeyedObject[obj_Association, fields_List, opts_, i_, key_] :=
	Module[{delimiter, header},
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = formatHeader[key, Length @ obj, fields, delimiter, True];
		sowLine[header, i];
		encodeKeyedRows[obj, fields, opts, i + 1]]


encodeKeyedRows[obj_Association, fields_List, opts_, rowDepth_] :=
	Module[{delimiter = Lookup[opts, "Delimiter", defaultDelimiter]},
		Scan[
			With[{entryKey = #[[1]], entryVal = #[[2]]},
				sowLine[
					encodeKey[entryKey] <> colon <> space <>
						StringRiffle[encodePrimitive[#, opts] & /@ extractTabularRow[entryVal, fields], delimiter],
					rowDepth]] &,
			Normal @ obj]]


(* ::Text:: *)
(*Arrays:*)


encodeValue[expr_?arrayQ, opts_, i_, key_] :=
	Module[
		{n = Length @ expr,
		 delimiter = Lookup[opts, "Delimiter", defaultDelimiter]},
		
		If[n == 0,
			sowLine[If[key === None, emptyArrayLiteral,
				encodeKey[key] <> colon <> space <> emptyArrayLiteral], i];
			Return[]];
	
		Which[
			arrayPrimitivesQ @ expr,
				encodeArrayPrimitives[expr, opts, i, key],
			arrayArraysQ @ expr,
				encodeArrayArrays[expr, opts, i, key],
			arrayObjectsQ @ expr,
				With[
					{fields = detectTabularHeader[expr, delimiter]},
					If[fields =!= None && (key =!= None || i === 0),
						encodeArrayObjects[expr, fields, opts, i, key],
						encodeMixedArray[expr, opts, i, key]]],
			True, (* this will further classify *)
				encodeMixedArray[expr, opts, i, key]]]


encodeArrayPrimitives[arr_, opts_, i_, key_] :=
	Module[
		{joined, header, delimiter},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		joined = StringRiffle[encodePrimitive[#, opts] & /@ arr,
			delimiter];
		header = encodeHeader[key, Length @ arr, opts];
		sowLine[header <> space <> joined, i]
	]


encodeArrayArrays[arr_, opts_, i_, key_] :=
	Module[
		{header, delimiter},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = encodeHeader[key, Length @ arr, opts];
		sowLine[header, i];
		
		Scan[
			If[AllTrue[#, primitiveQ], (* array of primitives *)
				Module[
					{vals, joined},
					
					vals = encodePrimitive[#, opts] & /@ #;
					joined = StringRiffle[vals, delimiter];
					sowLine[listItemPrefix <>
						encodeHeader[None, Length@#, opts] <>
						If[joined === emptyString, emptyString, space <> joined],
						i + 1]],
				(* else, nested non-primitive array as a list item *)
				sowLine[listItemPrefix <> encodeHeader[None, Length@#, opts], i + 1];
				encodeArrayContent[#, opts, i + 2]] &,
		arr]]


encodeArrayObjects[arr_, fields_, opts_, i_, key_] :=
	Module[
		{delimiter, header},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = formatHeader[key, Length @ arr, fields, delimiter];
		sowLine[header, i];
		encodeTabularRows[arr, opts, i + 1, fields]]


encodeMixedArray[arr_, opts_, i_, key_] :=
	Module[
		{delimiter, header, joined},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = encodeHeader[key, Length @ arr, opts];
		sowLine[header, i];
		
		Scan[
			Which[
				primitiveQ[#],
					sowLine[listItemPrefix <> encodePrimitive[#, opts], i + 1],
				objectQ[#],
					encodeObjectAsListItem[#, opts, i + 1],
				arrayQ[#],
					If[arrayPrimitivesQ[#],
						(* inline array *)
						joined = StringRiffle[encodePrimitive[#, opts] & /@ #, delimiter];
						sowLine[
							listItemPrefix <> encodeHeader[None, Length @ #, opts] <>
								If[joined === emptyString, emptyString, space <> joined],
							i + 1],
						(* §9.4: non-inline array in list-item position MUST use list form *)
						sowLine[listItemPrefix <> encodeHeader[None, Length @ #, opts], i + 1];
						encodeArrayContent[#, opts, i + 2]]] &,
			arr]]


encodeArrayContent[arr_, opts_, depth_] :=
	Module[
		{del = Lookup[opts, "Delimiter", defaultDelimiter]},
		
		If[Length @ arr == 0, Return[]];
		Which[
			arrayArraysQ[arr],
				Scan[If[AllTrue[#, primitiveQ],
					With[
						{joined = StringRiffle[encodePrimitive[#, opts] & /@ #, del],
						 header = encodeHeader[None, Length[#], opts]},
						sowLine[listItemPrefix <> header <> If[joined =!= emptyString, space <> joined, emptyString], depth]],
					sowLine[listItemPrefix <> encodeHeader[None, Length[#], opts], depth];
					encodeArrayContent[#, opts, depth + 1]] &, arr],
			True,
				Scan[Which[
						primitiveQ @ #,
							sowLine[listItemPrefix <> encodePrimitive[#, opts], depth],
						objectQ @ #,
							encodeObjectAsListItem[#, opts, depth],
						arrayQ @ #,
							If[arrayPrimitivesQ[#],
								With[{joined = StringRiffle[encodePrimitive[#, opts] & /@ #, del]},
									sowLine[listItemPrefix <> encodeHeader[None, Length[#], opts] <>
										If[joined =!= emptyString, space <> joined, emptyString], depth]],
								sowLine[listItemPrefix <> encodeHeader[None, Length[#], opts], depth];
								encodeArrayContent[#, opts, depth + 1]]] &,
					arr]]]


encodeTabularRows[arr_, opts_, i_, fields_] :=
	Module[{delimiter = Lookup[opts, "Delimiter", defaultDelimiter]},
		Scan[sowLine[StringRiffle[
					encodePrimitive[#, opts] & /@ extractTabularRow[#, fields],
					delimiter],
				i] &,
			arr]]


encodeObjectAsListItem[obj_, opts_, i_] :=
	Module[
		{pairs, firstKey, firstVal, delimiter, joined, tabularFields, keyedFields},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		pairs = Normal @ obj;
		
		(* §10: Empty object list item is the bare marker "-" *)
		If[pairs === {},
			sowLine[listItemMarker, i]; Return[]];
		
		firstKey = First @ Keys @ obj;
		firstVal = obj @ firstKey;
		
		Which[
			primitiveQ[firstVal],
				sowLine[listItemPrefix <> encodeKey[firstKey] <> colon <> space <>
						encodePrimitive[firstVal, opts], i],
			arrayQ[firstVal],
				Which[
					Length[firstVal] == 0,
						sowLine[listItemPrefix <> encodeKey[firstKey] <> colon <> space <> emptyArrayLiteral, i],
					arrayPrimitivesQ[firstVal],
						joined = StringRiffle[encodePrimitive[#, opts] & /@ firstVal, delimiter];
						sowLine[listItemPrefix <> encodeKey[firstKey] <> encodeHeader[None,
							Length@firstVal, opts] <> If[joined === emptyString, emptyString, space <> joined], i],
					True,
						tabularFields = If[arrayObjectsQ[firstVal],
							detectTabularHeader[firstVal, delimiter], None];
						sowLine[listItemPrefix <> formatHeader[firstKey, Length[firstVal], tabularFields, delimiter], i];
						If[tabularFields =!= None,
							encodeTabularRows[firstVal, opts, i + 2, tabularFields],
							encodeArrayContent[firstVal, opts, i + 2]]],
			objectQ[firstVal],
				keyedFields = detectKeyedTabularHeader[firstVal];
				If[keyedFields =!= None,
					sowLine[listItemPrefix <> formatHeader[firstKey, Length[firstVal], keyedFields, delimiter, True], i];
					encodeKeyedRows[firstVal, keyedFields, opts, i + 2],
					sowLine[listItemPrefix <> encodeKey[firstKey] <> colon, i];
					If[firstVal =!= <||>,
						Scan[
							encodeKeyValuePair[#[[1]], #[[2]], opts, i + 2] &,
							Normal @ firstVal]]]];
		
		Scan[
			With[{childKey = #[[1]], childVal = #[[2]]},
				encodeKeyValuePair[childKey, childVal, opts, i + 1]] &,
			Rest[pairs]]]


(* ::Section:: *)
(*Package Footer*)


End[];
