(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


BeginPackage["Taggar`TOON`"];


ToTOON::usage =
	"ToTOON[expr] converts WL expr into TOON format.";
FromTOON::usage =
	"FromTOON[string] converts TOON string into WL expression.";


Begin["`Private`"];


(* ::Section:: *)
(*Definitions*)


Get /@ {
	"Taggar`TOON`Encoder`",
	"Taggar`TOON`Decoder`",
	"Taggar`TOON`EncodeUtils`",
	"Taggar`TOON`DecodeUtils`",
	"Taggar`TOON`Constants`"
}


ClearAll @ ToTOON;
Options[ToTOON] = {
	"Delimiter" -> defaultDelimiter,
	"Indent" -> defaultIndentation,
	"KeyFolding" -> defaultKeyFolding,
	"FlattenDepth" -> defaultKeyFoldingDepth
};
SyntaxInformation[ToTOON] = {"ArgumentsPattern" -> {_, OptionsPattern[]}};
ToTOON::unsupp = "Unsupported type `2`, converting to null. Value: `1`";
ToTOON::badopt = "Invalid value for option `1`: `2`.";

ToTOON[expr_, opts : OptionsPattern[]] :=
	Module[
		{assoc, delim, indent, keyfolding, depth},
		
		If[expr === None, Message[ToTOON::argx, ToTOON, 0]; Return @ $Failed];
		assoc = Association @ FilterRules[{opts}, Options[ToTOON]];
		
		delim = Lookup[assoc, "Delimiter", defaultDelimiter];
		If[!MemberQ[Values @ delimiters, delim],
			Message[ToTOON::badopt, "Delimiter", delim];
			Return[$Failed]];
			
		indent = Lookup[assoc, "Indent", defaultIndentation];
		If[!IntegerQ[indent] || indent < 1,
			Message[ToTOON::badopt, "Indent", indent];
			Return[$Failed]];
		
		keyfolding = Lookup[assoc, "KeyFolding", defaultKeyFolding];
		If[!MemberQ[{"Off", "Safe"}, keyfolding],
			Message[ToTOON::badopt, "KeyFolding", keyfolding];
			Return[$Failed]];
		
		depth = Lookup[assoc, "FlattenDepth", defaultKeyFoldingDepth];
		If[!MatchQ[depth, _Integer | Infinity] || depth < 0,
			Message[ToTOON::badopt, "FlattenDepth", depth];
			Return[$Failed]];
			
		encode[expr, assoc]]
ToTOON[] := (Message[ToTOON::argx, ToTOON]; $Failed)


ClearAll @ FromTOON
Options[FromTOON] = {
	"Indent" -> defaultIndentation,
	"Strict" -> True,
	"ExpandPaths" -> "Off"
};
FromTOON[str_String, opts : OptionsPattern[]] :=
	decode[str, Association @ FilterRules[{opts}, Options[FromTOON]]]


(* ::Section:: *)
(*Package Footer*)


End[];
EndPackage[];
