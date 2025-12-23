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
	"Taggar`TOON`Utils`",
	"Taggar`TOON`Constants`"
}


ClearAll @ ToTOON
Options[ToTOON] = {
	"Delimiter" -> ",",
	"Indent" -> 2
};
ToTOON::unsupp = "Unsupported type `2`, converting to null. Value: `1`";
ToTOON::badopt = "Invalid value for option `1`: `2`.";
ToTOON[expr_, opts : OptionsPattern[]] :=
	Module[
		{assoc, delim, indent},
		
		assoc = Association @ FilterRules[{opts}, Options[ToTOON]];
		
		delim = Lookup[assoc, "Delimiter", ","];
		If[!MemberQ[{",", "|", "\t"}, delim],
			Message[ToTOON::badopt, "Delimiter", delim];
			Return[$Failed];];
			
		indent = Lookup[assoc, "Indent", 2];
		If[!IntegerQ[indent] || indent < 1,
			Message[ToTOON::badopt, "Indent", indent];
			Return[$Failed];];
			
		encode[expr, assoc]
]


ClearAll @ FromTOON
FromTOON[str_String, opts : OptionsPattern[]] :=
	decode[expr, Association @ FilterRules[{opts}, Options[FromTOON]]]


(* ::Section:: *)
(*Package Footer*)


End[];
EndPackage[];
