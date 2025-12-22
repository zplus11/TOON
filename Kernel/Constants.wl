(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


(* ::Text:: *)
(*List markers*)


listItemMarker = "-";
listItemPrefix = "- ";


(* ::Text:: *)
(*Structural characters*)


comma = ",";
colon = ":";
space = " ";
stroke = "|";


(* ::Text:: *)
(*Brackets and braces*)


bracketOpen = "[";
bracketClose = "]";
braceOpen = "{";
braceClose = "}";


(* ::Text:: *)
(*Literals*)


literalNull = "null";
literalTrue = "true";
literalFalse = "false";


(* ::Text:: *)
(*Escape characters*)


backslash = "\\";
doubleQuote = "\"";
newLine = "\n";
carriageReturn = "\r";
tab = "\t";


(* ::Text:: *)
(*Delimiters*)


delimiters = <|"comma" -> comma,
                "tab" -> tab,
                "stroke" -> stroke|>;
defaultDelimiter = delimiters["comma"];


(* ::Text:: *)
(*Regex patters*)


regexPatterns =
	<|"structuralChars" -> "[\\[\\]{}]",
	  "controlChars" -> "[\\n\\r\\t]",
	  "numeric" -> "^-?\\d+(?:\\.\\d+)?(?:e[+-]?\\d+)?$",
	  "octal" -> "^0\\d+$",
	  "validKey" -> "^[A-Z_][\\w.]*$",
	  "headerLength" -> "^#?(\\d+)([|\\t])?$",
	  "integer" -> "^-?\\d+$"|>;


(* ::Text:: *)
(*Escape sequences*)


escapeSequences =
	<|"backslash" -> "\\\\",
      "doubleQuote" -> "\\\"",
      "newLine" -> "\\n",
      "carriageReturn" -> "\\r",
      "tab" -> "\\t"|>;
unescapeSequences =
	<|"n" -> newLine,
      "r" -> carriageReturn,
      "t" -> tab,
      "\\" -> backslash,
      "\"" -> doubleQuote|>;


(* ::Section:: *)
(*Package Footer*)


End[];
