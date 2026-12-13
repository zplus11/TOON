(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


(* ::Text:: *)
(*Normalising values. Converts Mathematica-specific types to JSON-compatible values before encoding:*)
(*- DateObject \[RightArrow] ISO 8601 strings*)
(*- Infinity/Indeterminate \[RightArrow] null*)
(*- Symbols \[RightArrow] null*)
(*- Negative zero \[RightArrow] zero*)
(*- Dataset \[RightArrow] Normal @ Dataset*)
(*- Quantity \[RightArrow] object form*)
(*- Rational a/b -> a/b in string form*)


normalise[value_] :=
	Which[
		value === Null, Null,
		BooleanQ @ value || IntegerQ @ value || StringQ @ value, value,
		value === 0. || value === -0., 0,
		MatchQ[value, _Rational],
			ToString@*normalise @ Numerator[value] <> slash <>
				ToString@*normalise @ Denominator[value],
		MatchQ[value, _Real],
			If[!NumericQ[value] || 2 value === value, Null, value],
		MatchQ[value, _Complex], value,
		DateObjectQ @ value, DateString[value, "ISODateTime"],
		ListQ @ value, normalise /@ value,
		(* Dataset -> list of associations *)
		MatchQ[value, _Dataset], normalise @ Normal @ value,
		(* Quantity -> quantity object *)
		MatchQ[value, _Quantity], 
			<|"Quantity" -> normalise @ QuantityMagnitude[value],
			"Unit" -> normalise @ QuantityUnit[value]|>,
		AssociationQ @ value, Association @
			KeyValueMap[
				#1 -> normalise[#2] &,
				value
			],
		MatchQ[value, _Missing], Null,
		True, Message[ToTOON::unsupp, value, Head @ value]; Null]


primitiveQ[value_] :=
	MatchQ[
		value,
		Null | True | False | _String |
		_Integer | _Rational | _Complex
	] || RealValuedNumberQ @ value


arrayQ = ListQ;


objectQ = AssociationQ;


arrayPrimitivesQ[l_List] := AllTrue[l, primitiveQ]
arrayPrimitivesQ[_] := False

arrayArraysQ[l_List] := AllTrue[l, arrayQ]
arrayArraysQ[_] := False

arrayObjectsQ[l_List] := AllTrue[l, objectQ]
arrayObjectsQ[_] := False


(* ::Text:: *)
(*Validation:*)


validUnquotedKeyQ[key_String] :=
	key =!= emptyString && StringMatchQ[key,
		RegularExpression[regexPatterns["validKey"]]]
validUnquotedKeyQ[_] := False


safeUnquotedQ[value_String, delimiter_: defaultDelimiter, isRoot_: False] :=
	Catch[
		If[value === emptyString, Throw[False]];
		If[StringStartsQ[value, space | tab] || StringEndsQ[value, space | tab], Throw[False]];
		If[
			MatchQ[value, literalNull | literalTrue | literalFalse],
			Throw[False]
		];
		If[StringContainsQ[value, {colon, doubleQuote, backslash}], Throw[False]];
		If[StringMatchQ[value, RegularExpression[regexPatterns @ "numeric"]], 
			Throw[False]];
		If[StringMatchQ[value, ___ ~~ RegularExpression[regexPatterns @ "structuralChars"] ~~ ___],
			Throw[False]];
		If[AnyTrue[ToCharacterCode[value], 0 <= # <= 31 &],
			Throw[False]];
		If[StringContainsQ[value, delimiter], Throw[False]];
		If[StringStartsQ[value, listItemMarker] || StringStartsQ[value, commentMarker], Throw[False]];
		If[isRoot && StringStartsQ[value, bomChar], Throw[False]];
		Throw[True]]
safeUnquotedQ[_, ___] := False


(* ::Text:: *)
(*Encoding strings:*)


escapeString[str_String] :=
	Module[{codes},
		codes = ToCharacterCode[str];
		(* §3: Unpaired surrogates (U+D800..U+DFFF) are not representable in TOON *)
		If[AnyTrue[codes, 16^^D800 <= # <= 16^^DFFF &],
			Message[ToTOON::encodeerr, "String contains unpaired surrogate code point"];
			Throw[$Failed]];
		doubleQuote <> StringReplace[str, {
			backslash -> backslash <> backslash,
			doubleQuote -> backslash <> doubleQuote,
			newLine -> backslash <> "n",
			carriageReturn -> backslash <> "r",
			tab -> backslash <> "t",
			c : CharacterRange[FromCharacterCode[0], FromCharacterCode[31]] :>
				"\\u" <> IntegerString[First[ToCharacterCode[c]], 16, 4]}] <> doubleQuote]
escapeString[expr_] := escapeString[ToString[expr]]


(* ::Text:: *)
(*Objects:*)


encodeKey[key_] :=
	If[validUnquotedKeyQ @ key,
		key,
		escapeString @ key]


encodeKeyValuePair[key_, value_, opts_, i_] :=
	If[primitiveQ[value],
		sowLine[
			encodeKey[key] <> colon <> space <> encodePrimitive[value, opts],
			i
		],
		encodeValue[value, opts, i, key]]


(* ::Text:: *)
(*Arrays & Tabular Detection:*)


encodeHeader[key_, n_, opts_] :=
	If[key === None,
		emptyString, encodeKey @ key] <>
		bracketOpen <> ToString @ n <> 
			With[{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[d === defaultDelimiter,
				emptyString, d]] <> bracketClose <> colon


(* §9.3: Recursively detect uniform primitive or nested-uniform object columns.
   Returns a list of field specs (key_String or key_String -> subFieldSpecs_List),
   or None if the array is not tabular-eligible. *)
detectTabularHeader[arr_List, delimiter_: defaultDelimiter] :=
	Module[{firstKeys, sortedKeys, specs, col, subSpec},
		If[arr === {} || !AllTrue[arr, objectQ], Return[None]];
		If[AnyTrue[arr, # === <||> &], Return[None]];
		firstKeys = Keys @ First @ arr;
		sortedKeys = Sort @ firstKeys;
		If[AnyTrue[Rest @ arr, Sort @ Keys[#] =!= sortedKeys &], Return[None]];

		specs = Table[
			col = (#[k] &) /@ arr;
			Which[
				AllTrue[col, primitiveQ],
					k,
				AllTrue[col, objectQ] && !AnyTrue[col, # === <||> &],
					subSpec = detectTabularHeader[col, delimiter];
					If[subSpec === None, Return[None, Module]];
					k -> subSpec,
				True,
					Return[None, Module]],
			{k, firstKeys}];
		specs]
detectTabularHeader[_, ___] := None


tabularArrayQ[arr_, delimiter_: defaultDelimiter] :=
	detectTabularHeader[arr, delimiter] =!= None


(* §9.5: Keyed tabular detection for objects of >= 2 uniform non-empty objects. *)
detectKeyedTabularHeader[obj_Association] :=
	If[Length[obj] < 2, None, detectTabularHeader[Values[obj]]]
detectKeyedTabularHeader[_] := None


(* Format a single field spec (leaf or nested field group) using the active delimiter *)
formatFieldSpec[k_String, delimiter_] := encodeKey[k]
formatFieldSpec[Rule[k_String, subFields_List], delimiter_] :=
	encodeKey[k] <> braceOpen <>
		StringRiffle[formatFieldSpec[#, delimiter] & /@ subFields, delimiter] <>
	braceClose


(* Extract leaf primitive values in depth-first pre-order of the field specs *)
extractTabularRow[obj_Association, fieldSpecs_List] :=
	Join @@ (If[StringQ[#], {obj[#]}, extractTabularRow[obj[#[[1]]], #[[2]]]] & /@ fieldSpecs)


formatHeader[key_, length_, fields_, delimiter_, keyed_: False] :=
	Module[
		{fieldsStr = emptyString, lengthStr},
		
		If[fields =!= None && fields =!= {},
			fieldsStr = braceOpen <> StringRiffle[formatFieldSpec[#, delimiter] & /@ fields, delimiter] <> braceClose];
		
		lengthStr = bracketOpen <> ToString[length] <>
			If[keyed, colon, emptyString] <>
			If[delimiter =!= defaultDelimiter, delimiter, emptyString] <>
			bracketClose;

		If[key =!= None,
			encodeKey[key] <> lengthStr <> fieldsStr <> colon,
			lengthStr <> fieldsStr <> colon]]


(* ::Section:: *)
(*Package Footer*)


End[];
