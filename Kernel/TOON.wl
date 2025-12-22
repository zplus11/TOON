(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


BeginPackage["Taggar`TOON`"];


ToTOON::usage =
	"ToTOON[expr] converts expr into TOON format.";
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
	"Delimiter" -> ","
};
ToTOON[expr_, opts : OptionsPattern[]] :=
	encode[expr, Association @ FilterRules[{opts}, Options[ToTOON]]]

ClearAll @ FromTOON
FromTOON[str_String, opts : OptionsPattern[]] :=
	decode[expr, Association @ FilterRules[{opts}, Options[FromTOON]]]


(* ::Section:: *)
(*Package Footer*)


End[];
EndPackage[];
