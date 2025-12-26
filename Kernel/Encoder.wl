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
				_][[2, 1]] // StringRiffle[#, "\n"] &]]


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
			With[{o = ToString@DecimalForm[expr, Infinity]},
				If[StringEndsQ[o, "."], o <> "0", o]],
		StringQ[expr],
			With[
				{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[safeUnquotedQ[expr, d], expr, escapeString[expr]]],
		MatchQ[expr, _Complex],
			Throw@escapeString[ToString[Re @ expr, InputForm] <>
				If[Im @ expr >= 0, "+", ""] <>
				ToString[Im @ expr, InputForm] <> "i"],
		True,
			ToString[expr, InputForm]
	]


(* ::Text:: *)
(*Objects:*)


encodeValue[expr_?objectQ /; expr === <||>, opts_, i_, key_] :=
	If[key === None,
		sowLine["", i],
		sowLine[encodeKey[key] <> ":", i]]


encodeValue[expr_?objectQ, opts_, i_, key_] :=
	Module[
		{depth = Lookup[opts, "FlattenDepth", defaultKeyFoldingDepth], foldedKey, rest,
		 delimiter = Lookup[opts, "Delimiter", defaultDelimiter]},
		
		(* if key-folding is enabled (safe mode) and depth is
		appropriate, we fold eligible (& sow) keys, segregating them
		from the rest *)
		If[key =!= None && Lookup[opts, "KeyFolding", "Off"] =!= defaultKeyFolding &&
			depth > 1,
				{foldedKey, rest} = foldHead[expr, depth];
				sowLine[If[key === None, foldedKey, encodeKey @ key <> "." <> foldedKey] <> 
					If[primitiveQ@rest, ": " <> encodePrimitive[rest, opts], ":"], i];
					(* if rest is primitive, we're done here *)
					If[!primitiveQ@rest,
						(* else continue encoding un-folded tail *)
						encodeValue[rest, opts, i+1, None]],
		
		(* fallback to original behaviour *)
		If[key =!= None, sowLine[encodeKey[key] <> ":", i]];
		
		Scan[
			encodeKeyValuePair[#[[1]], #[[2]], opts,
				If[key === None, i, i + 1]] &,
			Normal[expr]]]]


(* ::Text:: *)
(*Arrays:*)


encodeValue[expr_?arrayQ, opts_, i_, key_] :=
	Module[
		{n = Length[expr], next = If[key === None, i, i + 1],
		 delimiter = Lookup[opts, "Delimiter", defaultDelimiter]},
		
		If[n == 0,
			sowLine[If[key === None, "[0]:", encodeKey[key] <> "[0]:"], i];
			Return[]];
	
		Which[
			arrayPrimitivesQ[expr],
				encodeArrayPrimitives[expr, opts, i, key],
			arrayArraysQ[expr],
				encodeArrayArrays[expr, opts, i, key],
			arrayObjectsQ[expr],
				With[
					{fields = detectTabularHeader[expr, delimiter]},
					If[fields =!= None,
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
		header = encodeHeader[key, Length[arr], opts];
		sowLine[header <> " " <> joined, i]
	]


encodeArrayArrays[arr_, opts_, i_, key_] :=
	Module[
		{header},
		
		header = encodeHeader[key, Length[arr], opts];
		sowLine[header, i];
		
		Scan[
			If[AllTrue[#, primitiveQ], (* array of primitives *)
				Module[
					{vals, joined, delimiter},
					
					delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
					vals = encodePrimitive[#, opts] & /@ #;
					joined = StringRiffle[vals, delimiter];
					sowLine[listItemPrefix <>
						encodeHeader[None, Length@#, opts] <>
						If[joined === "", "", " " <> joined],
						i + 1]],
				(* else, nested array, repeat *)
				encodeValue[#, opts, i + 1, None]] &,
		arr]]


encodeArrayObjects[arr_, fields_, opts_, i_, key_] :=
	Module[
		{delimiter, header},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = formatHeader[key, Length[arr], fields, delimiter];
		sowLine[header, i];
		
		Scan[sowLine[StringRiffle[
					encodePrimitive[#, opts] & /@ Lookup[#, fields],
				delimiter], i + 1] &, arr]]


encodeMixedArray[arr_, opts_, i_, key_] :=
	Module[
		{delimiter, header, tabularFields, joined},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = encodeHeader[key, Length[arr], opts];
		sowLine[header, i];
		
		Scan[
			Which[
				primitiveQ[#],
					sowLine[listItemPrefix <> encodePrimitive[#, opts], i + 1],
				objectQ[#],
					encodeObjectAsListItem[#, opts, i + 1],
				arrayQ[#],
					With[
						{ah = "[" <> ToString@Length@# <> 
							With[{d = Lookup[opts, "Delimiter", defaultDelimiter]},
							If[d === defaultDelimiter,
								"", d]] <> "]"},
						If[arrayPrimitivesQ[#],
							(* inline array *)
							joined = StringRiffle[encodePrimitive[#, opts] & /@ #, delimiter];
							sowLine[
								listItemPrefix <> ah <> ":" <>
									If[joined === "", "", " " <> joined],
								i + 1],
							(* non-inline array *)
							tabularFields = If[arrayObjectsQ[#],
								detectTabularHeader[#, delimiter],
								None];
							sowLine[listItemPrefix <> If[tabularFields === None,
									ah <> ":",
									ah <> "{" <>
									StringRiffle[tabularFields, delimiter] <> "}:"],
								i + 1];
							encodeArrayContent[#, opts, i + 2]]]] &,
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
					sowLine[listItemPrefix <> encodeKey[firstKey] <> encodeHeader[None,
						Length@firstVal, opts] <> If[joined === "", "", " " <> joined],
						i],
					tabularFields = If[arrayObjectsQ[firstVal],
						detectTabularHeader[firstVal, delimiter], None];
					sowLine[listItemPrefix <> encodeKey[firstKey] <> "[" <>
							ToString@Length[firstVal] <> "]" <> If[tabularFields === None, ":",
								"{" <> StringRiffle[tabularFields, delimiter] <> "}:"],
						i];
					encodeArrayContent[firstVal, opts, i + 2]],
			True,
				sowLine[listItemPrefix, i];
				encodeKeyValuePair[firstKey, firstVal, opts, i + 1]];
			
		Scan[
			encodeKeyValuePair[#[[1]], #[[2]], opts, i + 1] &,
			Rest[pairs]]]


(* ::Section:: *)
(*Package Footer*)


End[];
