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


normalise[value_] :=
	Which[
		value === Null, Null,
		BooleanQ[value] || IntegerQ[value] || StringQ[value], value,
		MatchQ[value, 0. | -0.], 0,
		MatchQ[value, _Real], If[2 value === value, Null, value],
		DateObjectQ[value], DateString[value, "ISODateTime"],
		ListQ[value], normalise /@ value,
		AssociationQ[value], Association @
			KeyValueMap[
				#1 -> normalise[#2] &,
				value
			],
		True, Null
	]


primitiveQ[value_] :=
	MatchQ[
		value,
		Null | _Integer | True | False | _String
	] || RealValuedNumberQ[value]


(* ::Text:: *)
(*Validation*)


validUnquotedKeyQ[key_String] :=
	key =!= "" && StringMatchQ[key,
		RegularExpression[regexPatterns["validKey"]],
		IgnoreCase -> True
	]
validUnquotedKeyQ[_] := False


safeUnquotedQ[value_String, delimiter_: defaultDelimiter] :=
	Catch[
		If[value === "", Throw[False]];
		If[value =!= StringTrim[value], Throw[False]];
		If[
			MatchQ[value, literalNull | literalTrue | literalFalse],
			Throw[False]
		];
		If[StringContainsQ[value, {":", "\"", "\\"}], Throw[False]];
		If[StringMatchQ[value, ___ ~~ RegularExpression["[\\[\\]{}]"] ~~ ___],
			Throw[False]];
		If[StringMatchQ[value, ___ ~~ RegularExpression["[\\n\\r\\t]"] ~~ ___],
			Throw[False]];
		If[StringContainsQ[value, delimiter], Throw[False]];
		If[StringStartsQ[value, listItemMarker], Throw[False]];
		Throw @ True
	]
safeUnquotedQ[_, ___] := False


(* ::Text:: *)
(*Formatting*)


escapeString[str_] :=
	doubleQuote <> StringReplace[
		ToString @ str,
		{backslash -> backslash <> backslash,
		 doubleQuote -> backslash <> doubleQuote,
		 newLine -> backslash <> "n",
		 carriageReturn -> backslash <> "r",
		 tab -> backslash <> "t"}
	] <> doubleQuote


(* ::Section:: *)
(*Package Footer*)


End[];
