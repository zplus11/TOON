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


dot = ".";
comma = ",";
colon = ":";
space = " ";
pipe = "|";
emptyString = "";
plus = "+";
slash = "/";


(* ::Text:: *)
(*Misc*)


iota = "i";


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
(*Options*)


delimiters = <|"comma" -> comma,
                "tab" -> tab,
                "pipe" -> pipe|>;
defaultDelimiter = delimiters["comma"];


defaultIndentation = 2;


keyFolding = {"Off", "Safe"};
defaultKeyFolding = "Off";


defaultKeyFoldingDepth = Infinity;


(* ::Text:: *)
(*Regex patters*)


regexPatterns =
	<|"structuralChars" -> "[\\[\\]{}]",
	  "controlChars" -> "[\\n\\r\\t]",
	  "numeric" -> "[+-]?(\\d+\\.?\\d*|\\.\\d+)([eE][+-]?\\d+)?",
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
