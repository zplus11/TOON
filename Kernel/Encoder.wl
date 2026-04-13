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
		BooleanQ @ expr,
			If[expr, literalTrue, literalFalse],
		IntegerQ @ expr,
			ToString[expr, InputForm],
		MatchQ[expr, _Real],
			With[{o = ToString @ DecimalForm[expr, Infinity]},
				(* if decimal part 0 (of the form x.), convert it 
					to x.0 *)
				If[StringEndsQ[o, dot], o <> "0", o]],
		StringQ @ expr,
			With[
				{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[safeUnquotedQ[expr, d], expr, escapeString[expr]]],
		MatchQ[expr, _Complex], (* special treatment of complex numbers :) *)
			Throw @ escapeString[ToString[Re @ expr, InputForm] <>
				If[Im @ expr >= 0, plus, emptyString] <>
				ToString[Im @ expr, InputForm] <> iota],
				(* Complex[a, b] -> a+bi *)
		True, (* fallback *)
			ToString[expr, InputForm]
	]


(* ::Text:: *)
(*Below we write encodeValue which is a master function for all types of inputs.*)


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
		{depth = Lookup[opts, "FlattenDepth", defaultKeyFoldingDepth], foldedKeys, foldedKey, rest,
		 delimiter = Lookup[opts, "Delimiter", defaultDelimiter], combinedKey, newOpts,
		 currentForbidden = If[ValueQ[$ToTOONForbiddenPaths], $ToTOONForbiddenPaths, Keys[expr]]},
		
		(* key folding *)
		If[key =!= None && Lookup[opts, "KeyFolding", "Off"] =!= defaultKeyFolding && depth > 1,
			If[Lookup[opts, "KeyFolding", "Off"] === "Safe" && !validUnquotedKeyQ[key],
				(* safe mode skips folding if the parent key itself requires quotes *)
				Null,
				{foldedKeys, rest} = foldHead[expr, depth - 1, key, currentForbidden, opts];
				foldedKey = StringRiffle[foldedKeys, dot];
				combinedKey = If[foldedKey === emptyString, encodeKey[key], encodeKey[key] <> dot <> foldedKey];
				
				(* decrease the depth limit for children *)
				newOpts = Append[opts, "FlattenDepth" -> Max[0, depth - 1 - Length @ foldedKeys]];
				
				If[primitiveQ[rest],
					sowLine[combinedKey <> colon <> space <> encodePrimitive[rest, newOpts], i],
					If[arrayQ[rest],
						(* Forward combined key to prevent newline array breaks *)
						encodeValue[rest, newOpts, i, combinedKey],
						sowLine[combinedKey <> colon, i];
						Scan[
							With[{childKey = #[[1]], childVal = #[[2]]},
								Block[{$ToTOONForbiddenPaths = 
									StringDrop[#, StringLength[childKey] + 1] & /@ 
										Select[currentForbidden, StringStartsQ[#, childKey <> dot] &]},
									encodeKeyValuePair[childKey, childVal, newOpts, i + 1]]] &,
							Normal @ rest]]];
				Return[]]];
		
		(* fallback to original behaviour: no key folding *)
		If[key =!= None,
			sowLine[encodeKey @ key <> colon, i];
			newOpts = Append[opts, "FlattenDepth" -> Max[0, depth - 1]],
			newOpts = opts];
		
		Scan[
			With[{childKey = #[[1]], childVal = #[[2]]},
				Block[{$ToTOONForbiddenPaths = 
					StringDrop[#, StringLength[childKey] + 1] & /@ 
						Select[currentForbidden, StringStartsQ[#, childKey <> dot] &]},
					encodeKeyValuePair[childKey, childVal, newOpts, If[key === None, i, i + 1]]]] &,
			Normal @ expr]]


(* ::Text:: *)
(*Arrays:*)


encodeValue[expr_?arrayQ, opts_, i_, key_] :=
	Module[
		{n = Length @ expr, next = If[key === None, i, i + 1],
		 delimiter = Lookup[opts, "Delimiter", defaultDelimiter]},
		
		If[n == 0,
			sowLine[If[key === None, bracketOpen <> "0" <> bracketClose <> colon,
				encodeKey[key] <> bracketOpen <> "0" <> bracketClose <> colon], i];
			Return[]];
	
		Which[
			arrayPrimitivesQ @ expr,
				encodeArrayPrimitives[expr, opts, i, key],
			arrayArraysQ @ expr,
				encodeArrayArrays[expr, opts, i, key],
			arrayObjectsQ @ expr,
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
		header = encodeHeader[key, Length @ arr, opts];
		sowLine[header <> space <> joined, i]
	]


encodeArrayArrays[arr_, opts_, i_, key_] :=
	Module[
		{header},
		
		header = encodeHeader[key, Length @ arr, opts];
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
						If[joined === emptyString, emptyString, space <> joined],
						i + 1]],
				(* else, nested array, repeat *)
				encodeValue[#, opts, i + 1, None]] &,
		arr]]


encodeArrayObjects[arr_, fields_, opts_, i_, key_] :=
	Module[
		{delimiter, header},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		header = formatHeader[key, Length @ arr, fields, delimiter];
		sowLine[header, i];
		
		Scan[sowLine[StringRiffle[
					encodePrimitive[#, opts] & /@ Lookup[#, fields],
				delimiter], i + 1] &, arr]]


encodeMixedArray[arr_, opts_, i_, key_] :=
	Module[
		{delimiter, header, tabularFields, joined},
		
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
					With[
						{ah = bracketOpen <> ToString@Length@# <> 
							With[{d = Lookup[opts, "Delimiter", defaultDelimiter]},
							If[d === defaultDelimiter,
								emptyString, d]] <> bracketClose},
						If[arrayPrimitivesQ[#],
							(* inline array *)
							joined = StringRiffle[encodePrimitive[#, opts] & /@ #, delimiter];
							sowLine[
								listItemPrefix <> ah <> colon <>
									If[joined === emptyString, emptyString, space <> joined],
								i + 1],
							(* non-inline array *)
							tabularFields = If[arrayObjectsQ[#],
								detectTabularHeader[#, delimiter],
								None];
							sowLine[listItemPrefix <> If[tabularFields === None,
									ah <> colon,
									ah <> braceOpen <>
									StringRiffle[tabularFields, delimiter] <> braceClose <> colon],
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
		{pairs, firstKey, firstVal, delimiter, joined, tabularFields,
		 currentForbidden = If[ValueQ[$ToTOONForbiddenPaths], $ToTOONForbiddenPaths, Keys[obj]]},
		
		delimiter = Lookup[opts, "Delimiter", defaultDelimiter];
		pairs = Normal @ obj;
		
		If[pairs === {},
			sowLine[listItemPrefix, i]; Return[]];
		
		firstKey = First @ Keys @ obj;
		firstVal = obj @ firstKey;
		
		Which[
			primitiveQ[firstVal],
				sowLine[listItemPrefix <> encodeKey[firstKey] <> colon <> space <>
						encodePrimitive[firstVal, opts], i],
			arrayQ[firstVal],
				If[arrayPrimitivesQ[firstVal],
					joined = StringRiffle[encodePrimitive[#, opts] & /@ firstVal, delimiter];
					sowLine[listItemPrefix <> encodeKey[firstKey] <> encodeHeader[None,
						Length@firstVal, opts] <> If[joined === emptyString, emptyString, space <> joined], i],
					tabularFields = If[arrayObjectsQ[firstVal],
						detectTabularHeader[firstVal, delimiter], None];
					sowLine[listItemPrefix <> encodeKey[firstKey] <> bracketOpen <>
							ToString@Length[firstVal] <> bracketClose <> If[tabularFields === None, colon,
								braceOpen <> StringRiffle[tabularFields, delimiter] <> braceClose <> colon], i];
					encodeArrayContent[firstVal, opts, i + 2]],
			True,
				sowLine[listItemPrefix, i];
				Block[{$ToTOONForbiddenPaths = 
						StringDrop[#, StringLength[firstKey] + 1] & /@ 
							Select[currentForbidden, StringStartsQ[#, firstKey <> dot] &]},
					encodeKeyValuePair[firstKey, firstVal, opts, i + 1]]];
		
		Scan[
			With[{childKey = #[[1]], childVal = #[[2]]},
				Block[{$ToTOONForbiddenPaths = 
						StringDrop[#, StringLength[childKey] + 1] & /@ 
							Select[currentForbidden, StringStartsQ[#, childKey <> dot] &]},
					encodeKeyValuePair[childKey, childVal, opts, i + 1]
				]] &,
			Rest[pairs]]]


(* ::Section:: *)
(*Package Footer*)


End[];
