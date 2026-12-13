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
emptyArrayLiteral = "[]";
commentMarker = "#";
plus = "+";
slash = "/";
bomChar = FromCharacterCode[16^^FEFF];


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


(* ::Text:: *)
(*Regex patterns*)


regexPatterns = <|
	"structuralChars" -> "[\\[\\]{}]",
	"controlChars" -> "[\\x00-\\x1f]",
	"numeric" -> "^[+-]?[0-9]+(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?$",
	"jsonNumber" -> "^-?(?:0|[1-9][0-9]*)(?:\\.[0-9]+)?(?:[eE][+-]?[0-9]+)?$",
	"validKey" -> "^[A-Za-z_][A-Za-z0-9_.]*$",
	"headerLength" -> "^(?:0|[1-9][0-9]*)$",
	"integer" -> "^-?[0-9]+$"|>;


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
