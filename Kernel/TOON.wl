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


General::badopt = "Invalid value for option `1`: `2`.";


ClearAll @ ToTOON;
Options[ToTOON] = {
	"Delimiter" -> defaultDelimiter,
	"Indent" -> defaultIndentation,
	"KeyFolding" -> defaultKeyFolding,
	"FlattenDepth" -> defaultKeyFoldingDepth
};
SyntaxInformation[ToTOON] = {"ArgumentsPattern" -> {_, OptionsPattern[]}};
ToTOON::unsupp = "Unsupported type `2`, converting to null. Value: `1`";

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
SyntaxInformation[FromTOON] = {"ArgumentsPattern" -> {_, OptionsPattern[]}};
FromTOON::decodeerr = "`1`";
FromTOON::strreq = "String expected at position 1. Value: `1`";

FromTOON[str_String, opts : OptionsPattern[]] :=
	Module[
		{fullOpts, indent, strict, expandPaths},

		fullOpts = Association @ Merge[{Options[FromTOON], FilterRules[{opts}, Options[FromTOON]]}, Last];
		
		indent = fullOpts["Indent"];
		If[!IntegerQ[indent] || indent < 1,
			Message[FromTOON::badopt, "Indent", indent]; Return @ $Failed];
			
		strict = fullOpts["Strict"];
		If[!BooleanQ[strict],
			Message[FromTOON::badopt, "Strict", strict]; Return @ $Failed];
			
		expandPaths = fullOpts["ExpandPaths"];
		If[!MemberQ[{"Off", "On"}, expandPaths], (* Adjust allowed values based on your spec *)
			Message[FromTOON::badopt, "ExpandPaths", expandPaths]; Return @ $Failed];
			
		decode[str, fullOpts]
	]

FromTOON[] := (Message[FromTOON::argx, FromTOON, 0]; $Failed)
FromTOON[expr : Except[_String], opts : OptionsPattern[]] := 
	(Message[FromTOON::strreq, expr]; $Failed)


(* ::Section:: *)
(*Package Footer*)


End[];
EndPackage[];
