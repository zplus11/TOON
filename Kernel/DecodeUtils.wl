(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


toParsedLines[source_String, indentSize_Integer, strict_?BooleanQ] :=
	Module[{rawLines, processLine},
		If[StringTrim[source] === "", Return[{}]];
		
		(* All to keep empty lines at the end if any *)
		rawLines = StringSplit[source, "\n", All];
		
		processLine[raw_, lineNum_] :=
			Module[{indent, content, depth, isBlank},
				indent = StringLength[raw] - StringLength[StringTrim[raw, StartOfString ~~ " "..]];
				content = StringDrop[raw, indent];
				depth = Quotient[indent, indentSize];
				isBlank = StringTrim[content] === "";
				
				If[strict && !isBlank,
					If[StringContainsQ[StringTake[raw, indent], "\t"],
						Message[FromTOON::decodeerr, "Tabs not allowed in indentation in strict mode (Line " <> 
							ToString[lineNum] <> ")"];
						Throw[$Failed]];
					If[Mod[indent, indentSize] != 0,
						Message[FromTOON::decodeerr, "Indent must be exact multiple of " <> 
							ToString[indentSize] <> " (Line " <> ToString[lineNum] <> ")"];
						Throw[$Failed]]];
				
				<|
					"raw" -> raw,
					"indent" -> indent,
					"depth" -> depth,
					"content" -> StringTrim[content], (* Decoder expects stripped content *)
					"isBlank" -> isBlank,
					"lineNum" -> lineNum
				|>];
		
		MapIndexed[processLine[#1, First[#2]] &, rawLines]]


unescapeString[str_String] :=
	StringReplace[str, {
		"\\n" -> "\n",
		"\\t" -> "\t",
		"\\r" -> "\r",
		"\\\"" -> "\"",
		"\\\\" -> "\\"}]


parsePrimitive[token_String] :=
	Module[{t = StringTrim[token], numPattern, octalPattern},
		numPattern = RegularExpression["^-?\\d+(?:\\.\\d+)?(?:e[+-]?\\d+)?$"];
		octalPattern = RegularExpression["^-?0\\d+$"];
		
		Which[
			(* quoted string *)
			StringStartsQ[t, "\""],
				If[!StringEndsQ[t, "\""] || StringLength[t] < 2,
					Message[FromTOON::decodeerr, "Unterminated string: missing closing quote"];
					Throw[$Failed]];
				unescapeString[StringTake[t, {2, -2}]],
				
			(* literals *)
			t === literalNull, Null,
			t === literalTrue, True,
			t === literalFalse, False,
			
			(* numbers *)
			StringMatchQ[t, numPattern, IgnoreCase -> True] && !StringMatchQ[t, octalPattern],
				If[StringContainsQ[ToLowerCase[t], "e"] || StringContainsQ[t, "."],
					Interpreter["Number"][t], (* reals *)
					FromDigits[t] (* integers *)
				],
				
			(* fallback *)
			True, t]]


(* ::Section:: *)
(*Package Footer*)


End[];
