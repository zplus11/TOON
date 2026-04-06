(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


(* ::Text:: *)
(*Define your public and private symbols here:*)


decode[str_String, opts_Association] :=
	Module[
		{indentSize, strict, parsedLines, result},
		
		Block[
			{$FromTOONOptions = opts},
			
			indentSize = Lookup[$FromTOONOptions, "Indent", defaultIndentation];
			strict = Lookup[$FromTOONOptions, "Strict", True]; 
			
			parsedLines = Catch[toParsedLines[str, indentSize, strict]];
			If[parsedLines === $Failed, Return[$Failed]];
			If[parsedLines === {}, Return[<||>]];
			
			parsedLines]]


(* ::Section:: *)
(*Package Footer*)


End[];
