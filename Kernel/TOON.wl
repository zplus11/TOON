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
	"Indent" -> defaultIndentation
};
SyntaxInformation[ToTOON] = {"ArgumentsPattern" -> {_, OptionsPattern[]}};
ToTOON::unsupp = "Unsupported type `2`, converting to null. Value: `1`";
ToTOON::encodeerr = "`1`";

ToTOON[expr_, opts : OptionsPattern[]] :=
	Module[
		{assoc, delim, indent},
		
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
			
		Catch[encode[expr, assoc]]]
ToTOON[] := (Message[ToTOON::argx, ToTOON]; $Failed)


ClearAll @ FromTOON
Options[FromTOON] = {
	"Indent" -> defaultIndentation,
	"Strict" -> True
};
SyntaxInformation[FromTOON] = {"ArgumentsPattern" -> {_, OptionsPattern[]}};
FromTOON::decodeerr = "`1`";
FromTOON::strreq = "String expected at position 1. Value: `1`";

FromTOON[str_String, opts : OptionsPattern[]] :=
	Module[
		{fullOpts, indent, strict},

		fullOpts = Association @ Merge[{Options[FromTOON], FilterRules[{opts}, Options[FromTOON]]}, Last];
		
		indent = fullOpts["Indent"];
		If[!IntegerQ[indent] || indent < 1,
			Message[FromTOON::badopt, "Indent", indent]; Return @ $Failed];
			
		strict = fullOpts["Strict"];
		If[!BooleanQ[strict],
			Message[FromTOON::badopt, "Strict", strict]; Return @ $Failed];
			
		decode[str, fullOpts]
	]

FromTOON[] := (Message[FromTOON::argx, FromTOON, 0]; $Failed)
FromTOON[expr : Except[_String], opts : OptionsPattern[]] := 
	(Message[FromTOON::strreq, expr]; $Failed)


(* ::Section:: *)
(*Package Footer*)


End[];
EndPackage[];
