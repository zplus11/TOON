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
					If[StringContainsQ[StringTake[raw, indent], tab],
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
					"content" -> StringTrim[content], (* decoder expects stripped content *)
					"isBlank" -> isBlank,
					"lineNum" -> lineNum
				|>];
		
		MapIndexed[processLine[#1, First[#2]] &, rawLines]]


unescapeString[str_String] :=
	StringReplace[str, {
		escapeSequences @ "newLine" -> newLine,
		escapeSequences @ "tab" -> tab,
		escapeSequences @ "carriageReturn" -> carriageReturn,
		escapeSequences @ "doubleQuote" -> doubleQuote,
		escapeSequences @ "backslash" -> backslash}]


parsePrimitive[token_String] :=
	Module[{t = StringTrim[token], numPattern, octalPattern},
		numPattern = RegularExpression[regexPatterns @ "numeric"];
		octalPattern = RegularExpression[regexPatterns @ "octal"];
		
		Which[
			(* quoted string *)
			StringStartsQ[t, doubleQuote],
				If[!StringEndsQ[t, doubleQuote] || StringLength[t] < 2,
					Message[FromTOON::decodeerr, "Unterminated string: missing closing quote"];
					Throw[$Failed]];
				unescapeString[StringTake[t, {2, -2}]],
				
			(* literals *)
			t === literalNull, Null,
			t === literalTrue, True,
			t === literalFalse, False,
			
			(* numbers *)
			StringMatchQ[t, numPattern, IgnoreCase -> True] && !StringMatchQ[t, octalPattern],
				If[StringContainsQ[ToLowerCase[t], "e"] || StringContainsQ[t, dot],
					Interpreter["Number"][t], (* reals *)
					FromDigits[t] (* integers *)
				],
				
			(* fallback *)
			True, t]]


parseKey[keyStr_String] :=
	Module[{k = StringTrim[keyStr]},
		If[StringStartsQ[k, doubleQuote],
			If[!StringEndsQ[k, doubleQuote] || StringLength[k] < 2,
				Message[FromTOON::decodeerr, "Unterminated quoted key"];
				Throw[$Failed]];
			unescapeString[StringTake[k, {2, -2}]]
		,
			k
		]]

splitKeyValue[line_String] :=
	Module[{colonIdx, key, val},
		colonIdx = findUnquotedChar[line, colon];
		
		(* Fail silently. Let the caller (decodeListArray, decodeObject, etc.) 
		   decide if this means "primitive" or "syntax error" *)
		If[colonIdx === 0, Throw[$Failed]];
			
		key = StringTrim[StringTake[line, colonIdx - 1]];
		val = StringTrim[StringDrop[line, colonIdx]];
		{key, val}]


parseHeader[line_String] :=
	Module[
		{l, bracketStart, keyPart, key, bracketEnd, bracketContent, 
		 delimiter, lengthStr, length, afterBracket, braceEnd, fieldsContent, 
		 fieldTokens, fields},
		
		l = StringTrim[line];
		bracketStart = findUnquotedChar[l, bracketOpen];
		If[bracketStart === 0, Return[Null]];
		
		key = Null;
		If[bracketStart > 1,
			keyPart = StringTrim[StringTake[l, bracketStart - 1]];
			If[keyPart =!= emptyString, key = parseKey[keyPart]]];
			
		bracketEnd = findUnquotedChar[l, bracketClose, bracketStart];
		If[bracketEnd === 0, Return[Null]];
		
		bracketContent = StringTake[l, {bracketStart + 1, bracketEnd - 1}];
		If[StringStartsQ[bracketContent, "#"], 
			bracketContent = StringDrop[bracketContent, 1]];
			
		delimiter = ",";
		lengthStr = bracketContent;
		
		Which[
			StringEndsQ[bracketContent, tab], delimiter = tab; lengthStr = StringDrop[bracketContent, -1],
			StringEndsQ[bracketContent, pipe], delimiter = pipe; lengthStr = StringDrop[bracketContent, -1],
			StringEndsQ[bracketContent, comma], delimiter = comma; lengthStr = StringDrop[bracketContent, -1]];
			
		length = Quiet[Check[FromDigits[lengthStr], $Failed]];
		If[length === $Failed, Return[Null]];
		
		fields = Null;
		afterBracket = StringTrim[StringDrop[l, bracketEnd]];
		
		If[StringStartsQ[afterBracket, braceOpen],
			braceEnd = findUnquotedChar[afterBracket, braceClose];
			If[braceEnd === 0,
				Message[FromTOON::decodeerr, "Unterminated fields segment"];
				Throw[$Failed]];
			fieldsContent = StringTake[afterBracket, {2, braceEnd - 1}];
			fieldTokens = parseDelimitedValues[fieldsContent, delimiter];
			fields = Map[parseKey[StringTrim[#]] &, fieldTokens];
			afterBracket = StringTrim[StringDrop[afterBracket, braceEnd]]];
			
		If[!StringStartsQ[afterBracket, colon], Return[Null]];
		
		{key, length, delimiter, fields}]


isRowLine[line_String, delimiter_String] :=
	Module[{pos, char},
		{pos, char} = findFirstUnquoted[line, {delimiter, colon}];
		If[pos === 0, Return[True]];
		char === delimiter]


findUnquotedChar[line_String, targetChar_String, startIdx_Integer : 1] :=
	Module[{inQuotes = False, i = startIdx, len, charsList, char},
		charsList = Characters[line];
		len = Length[charsList];
		
		While[i <= len,
			char = charsList[[i]];
			
			If[char === doubleQuote,
				(* Check for match before toggling to mimic Python's pre-toggle yield state *)
				If[char === targetChar && !inQuotes, Return[i]];
				inQuotes = !inQuotes;
			, 
				If[char === backslash && i < len && inQuotes,
					(* Skip the backslash and the escaped character entirely *)
					i += 2; 
					Continue[];
				,
					If[char === targetChar && !inQuotes, Return[i]];
				]
			];
			i++;
		];
		
		0 (* returns 0 if not found *)
	]


findFirstUnquoted[line_String, targets_List, startIdx_Integer : 1] :=
	Module[{inQuotes = False, i = startIdx, len, charsList, char},
		charsList = Characters[line];
		len = Length[charsList];
		
		While[i <= len,
			char = charsList[[i]];
			
			If[char === doubleQuote,
				If[MemberQ[targets, char] && !inQuotes, Return[{i, char}]];
				inQuotes = !inQuotes;
			, 
				If[char === backslash && i < len && inQuotes,
					i += 2; 
					Continue[];
				,
					If[MemberQ[targets, char] && !inQuotes, Return[{i, char}]];
				]
			];
			i++;
		];
		
		{0, Null}
	]


parseDelimitedValues[line_String, delimiter_String] :=
	Module[{inQuotes = False, i = 1, len = StringLength[line], charsList, 
	        char, tokens = {}, lastSplit = 1, extract},
		
		charsList = Characters[line];
		
		(* Helper to safely slice the string without out-of-bounds errors *)
		extract[start_, end_] := If[start > end, "", StringTake[line, {start, end}]];
		
		While[i <= len,
			char = charsList[[i]];
			
			If[char === doubleQuote,
				If[char === delimiter && !inQuotes,
					AppendTo[tokens, extract[lastSplit, i - 1]];
					lastSplit = i + 1;
				];
				inQuotes = !inQuotes;
			, 
				If[char === backslash && i < len && inQuotes,
					i += 2; 
					Continue[];
				,
					If[char === delimiter && !inQuotes,
						AppendTo[tokens, extract[lastSplit, i - 1]];
						lastSplit = i + 1;
					];
				]
			];
			i++;
		];
		
		(* Always append the final token exactly like the python logic *)
		If[Length[tokens] > 0 || line =!= emptyString,
			AppendTo[tokens, extract[lastSplit, len]]
		];
		
		tokens
	]


(* ::Section:: *)
(*Package Footer*)


End[];
