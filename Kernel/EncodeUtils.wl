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
		value === 0., 0.,
		MatchQ[value, _Rational],
			ToString@*normalise @ Numerator[value] <> slash <>
				ToString@*normalise @ Denominator @ value,
		MatchQ[value, _Real], If[2 value === value, Null, value],
		MatchQ[value, _Complex], value,
		DateObjectQ @ value, DateString[value, "ISODateTime"],
		ListQ @ value, normalise /@ value,
		(* Dataset -> list of associations *)
		MatchQ[value, _Dataset], Normal @ value,
		(* Quantity -> quantity object *)
		MatchQ[value, _Quantity], 
			<|"Quantity" -> QuantityMagnitude[value],
			"Unit" -> QuantityUnit[value]|>,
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
		RegularExpression[regexPatterns["validKey"]],
		IgnoreCase -> True
	]
validUnquotedKeyQ[_] := False


safeUnquotedQ[value_String, delimiter_: defaultDelimiter] :=
	Catch[
		If[value === emptyString, Throw[False]];
		If[value =!= StringTrim[value], Throw[False]];
		If[
			MatchQ[value, literalNull | literalTrue | literalFalse],
			Throw[False]
		];
		If[StringContainsQ[value, {colon, doubleQuote, backslash}], Throw[False]];
		If[StringMatchQ[value, RegularExpression[regexPatterns @ "numeric"]], 
			Throw[False]];
		If[StringMatchQ[value, ___ ~~ RegularExpression[regexPatterns @ "structuralChars"] ~~ ___],
			Throw[False]];
		If[StringMatchQ[value, ___ ~~ RegularExpression[regexPatterns @ "controlChars"] ~~ ___],
			Throw[False]];
		If[StringContainsQ[value, delimiter], Throw[False]];
		If[StringStartsQ[value, listItemMarker], Throw[False]];
		Throw[True]]
safeUnquotedQ[_, ___] := False


(* ::Text:: *)
(*Encoding strings:*)


escapeString[str_] :=
	doubleQuote <> StringReplace[
		ToString @ str,
		{backslash -> backslash <> backslash,
		 doubleQuote -> backslash <> doubleQuote,
		 newLine -> backslash <> "n",
		 carriageReturn -> backslash <> "r",
		 tab -> backslash <> "t"}
	] <> doubleQuote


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


foldHead[expr_, depth_, rootKey_, forbiddenSuffixes_, opts_] :=
	Module[
		{keys = {}, cur = expr, d = depth, isSafe = Lookup[opts, "KeyFolding", "Off"] === "Safe", nextK, currentPath = emptyString},
		
		While[d > 0 && AssociationQ[cur] && Length[cur] == 1,
			nextK = First @ Keys[cur];
			If[isSafe,
				(* skip if the key requires quotes *)
				If[!validUnquotedKeyQ[nextK], Break[]];
				
				(* skip if the folded path collides with a forbidden suffix *)
				currentPath = If[currentPath === emptyString, nextK, currentPath <> dot <> nextK];
				If[MemberQ[forbiddenSuffixes, currentPath] || 
					AnyTrue[forbiddenSuffixes, StringStartsQ[#, currentPath <> dot] &], 
					Break[]]];
			keys = Append[keys, nextK];
			cur = First @ Values @ cur;
			d--];
		{keys, cur}]


(* ::Text:: *)
(*Arrays:*)


encodeHeader[key_, n_, opts_] :=
	If[key === None,
		emptyString, encodeKey @ key] <>
		bracketOpen <> ToString @ n <> 
			With[{d = Lookup[opts, "Delimiter", defaultDelimiter]},
				If[d === defaultDelimiter,
				emptyString, d]] <> bracketClose <> colon


encodeArrayContent[arr_, opts_, depth_] :=
	Module[
		{del = Lookup[opts, "Delimiter", defaultDelimiter],
		 tabular},
		
		If[Length @ arr == 0, Return[]];
		Which[
			arrayArraysQ[arr],
				Scan[If[AllTrue[#, primitiveQ],
					With[
						{vals = encodePrimitive[#, opts] & /@ #,
						joined = StringRiffle[encodePrimitive[#, opts] & /@ #, del],
						header = formatHeader[None, Length[#], None, del]},
						
						sowLine[listItemPrefix <> header <> If[joined != emptyString, space <> joined, emptyString], depth]],
							encodeValue[#, opts, depth, None]] &, arr],
			arrayObjectsQ[arr],
				tabular = detectTabularHeader[arr, del];
				If[tabular =!= None,
					Scan[sowLine[StringRiffle[encodePrimitive[#[#2], opts] & @@@ 
								Transpose[{ConstantArray[#, Length[tabular]], tabular}], del], depth] &,
						arr],
					Scan[encodeObjectAsListItem[#, opts, depth] &, arr]],
			True,
				Scan[Which[
						primitiveQ @ #,
							sowLine[listItemPrefix <> encodePrimitive[#, opts], depth],
						objectQ @ #,
							encodeObjectAsListItem[#, opts, depth],
						arrayQ @ #,
							encodeValue[#, opts, depth, None]] &,
					arr]]]


detectTabularHeader[arr_, delimiter_] :=
	Module[
		{firstKeys, firstKeySet},
		
		If[Length[arr] < 2, Return[None]];
		If[arr === {}, Return[None]];
		firstKeys = Keys @ First @ arr;
		
		Catch[Do[
			If[Sort @ Keys[obj] =!= Sort @ firstKeys, Throw[None]];
			If[!AllTrue[Values[obj], primitiveQ], Throw[None]],
			{obj, Rest @ arr}];
		Throw[firstKeys]]]


tabularArrayQ[arr_, delimiter_] :=
	detectTabularHeader[arr, delimiter] =!= None


formatHeader[key_, length_, fields_, delimiter_] :=
	Module[
		{fieldsStr = emptyString, lengthStr},
		
		If[fields =!= None && fields =!= {},
			fieldsStr = braceOpen <> StringRiffle[encodeKey /@ fields, delimiter] <> braceClose];
		
		If[delimiter =!= defaultDelimiter,
			lengthStr = bracketOpen <> ToString[length] <> delimiter <> bracketClose,
			lengthStr = bracketOpen <> ToString[length] <> bracketClose];

		If[key =!= None,
			encodeKey[key] <> lengthStr <> fieldsStr <> colon,
			lengthStr <> fieldsStr <> colon]]


(* ::Section:: *)
(*Package Footer*)


End[];
