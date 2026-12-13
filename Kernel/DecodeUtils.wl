(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


(* Trim only ASCII spaces (U+0020) per §1.2 and §12; never trim tabs or NBSP *)
trimSP[s_String] :=
	StringTrim[s, (StartOfString ~~ space..) | (space.. ~~ EndOfString)]

trimTrailingSP[s_String] :=
	StringTrim[s, space.. ~~ EndOfString]


(* §5.1, §12: Prepare lines in exact spec order:
   1. Strip single leading U+FEFF (BOM)
   2. Split on LF, strip single trailing CR
   3. Strip trailing spaces (U+0020)
   4. Remove comment lines (zero or more spaces followed by '#')
   5. Identify blank lines and compute indentation / depth *)
toParsedLines[source_String, indentSize_Integer, strict_?BooleanQ] :=
	Module[{src = source, rawLines, cleaned, result = {}, i, raw, line,
			leadingWS, wsLen, content, isOnlyWS, hasTab, spaceCount, tabCount, depth},
		
		(* 1. Single leading U+FEFF *)
		If[StringStartsQ[src, bomChar],
			src = StringDrop[src, 1]];
		
		If[src === emptyString, Return[{}]];
		
		(* 2. Split on LF and strip single trailing CR *)
		rawLines = StringSplit[src, newLine, All];
		cleaned = Map[
			If[StringEndsQ[#, carriageReturn], StringDrop[#, -1], #] &,
			rawLines];
		
		(* 3. Strip trailing spaces *)
		cleaned = trimTrailingSP /@ cleaned;
		
		(* 4 & 5. Filter comments, then validate indentation and classify blank lines *)
		Do[
			line = cleaned[[i]];
			(* §5.1: Comment line has zero or more SP (no tabs!) followed by '#' *)
			If[StringMatchQ[line, StartOfString ~~ (space...) ~~ commentMarker ~~ ___],
				Continue[]];
			
			(* Leading run of SP and HTAB *)
			leadingWS = First[StringCases[line, StartOfString ~~ ((space | tab)...), 1], ""];
			wsLen = StringLength[leadingWS];
			content = StringDrop[line, wsLen];
			isOnlyWS = (content === emptyString);
			
			If[isOnlyWS,
				(* In strict mode, a line with tabs only is an indentation error *)
				If[strict && StringContainsQ[leadingWS, tab],
					Message[FromTOON::decodeerr, "Tabs not allowed in indentation in strict mode (Line " <>
						ToString[i] <> ")"];
					Throw[$Failed]];
				AppendTo[result, <|
					"raw" -> line,
					"indent" -> 0,
					"depth" -> 0,
					"content" -> emptyString,
					"isBlank" -> True,
					"lineNum" -> i
				|>];
				Continue[]];
			
			hasTab = StringContainsQ[leadingWS, tab];
			If[strict,
				If[hasTab,
					Message[FromTOON::decodeerr, "Tabs not allowed in indentation in strict mode (Line " <>
						ToString[i] <> ")"];
					Throw[$Failed]];
				If[Mod[wsLen, indentSize] != 0,
					Message[FromTOON::decodeerr, "Indent must be exact multiple of " <>
						ToString[indentSize] <> " (Line " <> ToString[i] <> ")"];
					Throw[$Failed]];
				depth = Quotient[wsLen, indentSize],
				(* §14.4(3): Non-strict depth = T + floor(S / indentSize) *)
				tabCount = StringCount[leadingWS, tab];
				spaceCount = wsLen - tabCount;
				depth = tabCount + Quotient[spaceCount, indentSize]];
			
			AppendTo[result, <|
				"raw" -> line,
				"indent" -> wsLen,
				"depth" -> depth,
				"content" -> content,
				"isBlank" -> False,
				"lineNum" -> i
			|>],
			{i, Length[cleaned]}];
		
		result]


(* §7.1: Strict unescaping; rejects unknown escapes, short \u, and surrogate code points *)
unescapeString[str_String] :=
	Module[{chars = Characters[str], len, i = 1, out = {}, c, next, hex, cp},
		len = Length[chars];
		While[i <= len,
			c = chars[[i]];
			If[c === backslash,
				If[i >= len,
					Message[FromTOON::decodeerr, "Unterminated escape sequence"];
					Throw[$Failed]];
				next = chars[[i + 1]];
				Which[
					next === backslash, AppendTo[out, backslash]; i += 2,
					next === doubleQuote, AppendTo[out, doubleQuote]; i += 2,
					next === "n", AppendTo[out, newLine]; i += 2,
					next === "r", AppendTo[out, carriageReturn]; i += 2,
					next === "t", AppendTo[out, tab]; i += 2,
					next === "u",
						If[i + 5 > len,
							Message[FromTOON::decodeerr, "Truncated \\uXXXX escape"];
							Throw[$Failed]];
						hex = StringJoin[chars[[i + 2 ;; i + 5]]];
						If[!StringMatchQ[hex, RegularExpression["^[0-9a-fA-F]{4}$"]],
							Message[FromTOON::decodeerr, "Invalid \\uXXXX hex digits: " <> hex];
							Throw[$Failed]];
						cp = FromDigits[hex, 16];
						(* §7.1: Reject surrogate code points U+D800..U+DFFF *)
						If[16^^D800 <= cp <= 16^^DFFF,
							Message[FromTOON::decodeerr, "Surrogate escape not allowed: \\u" <> hex];
							Throw[$Failed]];
						AppendTo[out, FromCharacterCode[cp]];
						i += 6,
					True,
						Message[FromTOON::decodeerr, "Invalid escape sequence: \\" <> next];
						Throw[$Failed]],
				AppendTo[out, c];
				i++]];
		StringJoin[out]]


(* §7.4: Validate quoted token boundary (starts with '"' -> must close at last char) *)
parseQuotedToken[t_String] :=
	Module[{chars = Characters[t], len, i = 2, closed = False, c},
		len = Length[chars];
		If[len < 2 || chars[[1]] =!= doubleQuote,
			Message[FromTOON::decodeerr, "Unterminated quoted token"];
			Throw[$Failed]];
		While[i <= len,
			c = chars[[i]];
			If[c === backslash,
				i += 2; Continue[]];
			If[c === doubleQuote,
				If[i === len,
					closed = True; Break[],
					Message[FromTOON::decodeerr, "Unexpected characters after closing quote"];
					Throw[$Failed]]];
			i++];
		If[!closed,
			Message[FromTOON::decodeerr, "Unterminated quoted token: missing closing quote"];
			Throw[$Failed]];
		unescapeString[StringTake[t, {2, -2}]]]


(* §4: Decode a primitive value token *)
parsePrimitive[token_String] :=
	Module[{t = trimSP[token], val},
		Which[
			(* Quoted string *)
			StringStartsQ[t, doubleQuote],
				parseQuotedToken[t],
			(* Literals *)
			t === literalNull, Null,
			t === literalTrue, True,
			t === literalFalse, False,
			(* §4: Exact JSON number grammar *)
			StringMatchQ[t, RegularExpression[regexPatterns @ "jsonNumber"]],
				If[!StringContainsQ[t, dot] && !StringContainsQ[t, "e" | "E"],
					If[StringStartsQ[t, "-"],
						-FromDigits[StringDrop[t, 1]],
						FromDigits[t]],
					val = Read[StringToStream[StringReplace[t, {"e" | "E" -> "*^"}]], Number];
					If[MatchQ[val, _Rational], val = N[val]];
					If[MatchQ[val, _Real] && FractionalPart[val] == 0 && Abs[val] < 2^53,
						Round[val],
						val]],
			(* Otherwise -> string *)
			True, t]]


(* §7.4: Decode a key token *)
parseKey[keyStr_String] :=
	Module[{k = trimSP[keyStr]},
		If[StringStartsQ[k, doubleQuote],
			parseQuotedToken[k],
			k]]


splitKeyValue[line_String] :=
	Module[{colonIdx, key, val},
		colonIdx = findUnquotedChar[line, colon];
		If[colonIdx === 0, Throw[$Failed]];
		key = trimSP[StringTake[line, colonIdx - 1]];
		val = trimSP[StringDrop[line, colonIdx]];
		{key, val}]


(* §5.2(4): An array-header line has an unquoted colon and its first unquoted '[' precedes its first unquoted ':' *)
isArrayHeaderLine[content_String] :=
	Module[{bracketPos, colonPos},
		bracketPos = findUnquotedChar[content, bracketOpen];
		colonPos = findUnquotedChar[content, colon];
		colonPos > 0 && bracketPos > 0 && bracketPos < colonPos]


(* §6, §9.3, §9.5: Parse header line; throws $Failed on any §6/§14.2 header syntax error *)
parseHeader[line_String, strict : (True | False) : True] :=
	Module[
		{l = line, bracketStart, rawKeyPart, key, bracketEnd, bracketContent,
		 delimiter, isKeyed = False, rest, lengthStr, length, afterBracket,
		 braceEnd, fieldsContent, fields = Null, afterFields, inlinePart},
		
		bracketStart = findUnquotedChar[l, bracketOpen];
		If[bracketStart === 0, Return[Null]];
		
		key = Null;
		If[bracketStart > 1,
			rawKeyPart = StringTake[l, bracketStart - 1];
			If[StringEndsQ[rawKeyPart, space | tab],
				Message[FromTOON::decodeerr, "Whitespace not allowed between key and bracket segment"];
				Throw[$Failed]];
			key = parseKey[rawKeyPart]];
			
		bracketEnd = findUnquotedChar[l, bracketClose, bracketStart];
		If[bracketEnd === 0,
			Message[FromTOON::decodeerr, "Unclosed bracket segment in header"];
			Throw[$Failed]];
		
		bracketContent = StringTake[l, {bracketStart + 1, bracketEnd - 1}];
		delimiter = comma;
		rest = bracketContent;
		
		Which[
			StringEndsQ[bracketContent, tab],
				delimiter = tab; rest = StringDrop[bracketContent, -1],
			StringEndsQ[bracketContent, pipe],
				delimiter = pipe; rest = StringDrop[bracketContent, -1]];
		
		If[StringEndsQ[rest, colon],
			isKeyed = True;
			lengthStr = StringDrop[rest, -1],
			lengthStr = rest];
		
		If[!StringMatchQ[lengthStr, RegularExpression[regexPatterns @ "headerLength"]],
			Message[FromTOON::decodeerr, "Invalid array length in header: " <> bracketContent];
			Throw[$Failed]];
		length = FromDigits[lengthStr];
		
		afterBracket = StringDrop[l, bracketEnd];
		
		Which[
			StringStartsQ[afterBracket, braceOpen],
				braceEnd = findMatchingBrace[afterBracket, 1];
				If[braceEnd === 0,
					Message[FromTOON::decodeerr, "Unterminated fields segment in header"];
					Throw[$Failed]];
				fieldsContent = StringTake[afterBracket, {2, braceEnd - 1}];
				fields = parseFieldList[fieldsContent, delimiter, strict];
				afterFields = StringDrop[afterBracket, braceEnd];
				If[!StringStartsQ[afterFields, colon],
					Message[FromTOON::decodeerr, "Expected colon after header field list"];
					Throw[$Failed]];
				inlinePart = trimSP[StringDrop[afterFields, 1]],
			StringStartsQ[afterBracket, colon],
				If[isKeyed,
					Message[FromTOON::decodeerr, "Keyed header requires a field list"];
					Throw[$Failed]];
				inlinePart = trimSP[StringDrop[afterBracket, 1]],
			True,
				Message[FromTOON::decodeerr, "Expected '{' or ':' immediately after ']' in header"];
				Throw[$Failed]];
		
		If[fields =!= Null && inlinePart =!= emptyString,
			Message[FromTOON::decodeerr, "Fields-bearing header cannot have inline content"];
			Throw[$Failed]];
		
		<|
			"key" -> key,
			"length" -> length,
			"delimiter" -> delimiter,
			"fields" -> fields,
			"isKeyed" -> isKeyed,
			"inline" -> inlinePart
		|>]


(* Find matching '}' for '{' at startIdx, ignoring braces inside quoted spans *)
findMatchingBrace[str_String, startIdx_Integer] :=
	Module[{chars = Characters[str], len, i = startIdx, depth = 0, inQuotes = False, c},
		len = Length[chars];
		While[i <= len,
			c = chars[[i]];
			If[inQuotes,
				If[c === backslash && i < len, i += 2; Continue[]];
				If[c === doubleQuote, inQuotes = False],
				Which[
					c === doubleQuote, inQuotes = True,
					c === braceOpen, depth++,
					c === braceClose,
						depth--;
						If[depth === 0, Return[i]]]];
			i++];
		0]


(* §6, §9.3, §14.2: Recursively parse a header field list, checking delimiters, nesting, and duplicates *)
parseFieldList[fieldsContent_String, activeDelim_String, strict_?BooleanQ] :=
	Module[{chars = Characters[fieldsContent], len, i = 1, depth = 0, inQuotes = False,
			c, entries = {}, lastSplit = 1, rawEntries, specs, names,
			entry, trimmed, bracePos, rawName, nameLeftTrimmed, name, closePos, subFields},
		
		If[fieldsContent === emptyString,
			Message[FromTOON::decodeerr, "Empty field list in header"];
			Throw[$Failed]];
		
		len = Length[chars];
		While[i <= len,
			c = chars[[i]];
			If[inQuotes,
				If[c === backslash && i < len, i += 2; Continue[]];
				If[c === doubleQuote, inQuotes = False],
				Which[
					c === doubleQuote, inQuotes = True,
					c === braceOpen, depth++,
					c === braceClose,
						depth--;
						If[depth < 0,
							Message[FromTOON::decodeerr, "Unmatched '}' in field list"];
							Throw[$Failed]],
					depth === 0 && c === activeDelim,
						AppendTo[entries, If[lastSplit > i - 1, emptyString, StringTake[fieldsContent, {lastSplit, i - 1}]]];
						lastSplit = i + 1,
					depth === 0 && MemberQ[{comma, tab, pipe}, c] && c =!= activeDelim,
						Message[FromTOON::decodeerr, "Mismatched delimiter in header field list"];
						Throw[$Failed]]];
			i++];
		
		If[inQuotes || depth != 0,
			Message[FromTOON::decodeerr, "Unterminated quote or brace in header field list"];
			Throw[$Failed]];
		
		AppendTo[entries, If[lastSplit > len, emptyString, StringTake[fieldsContent, {lastSplit, len}]]];
		
		specs = Table[
			trimmed = trimSP[entry];
			If[trimmed === emptyString,
				Message[FromTOON::decodeerr, "Empty field entry in header field list"];
				Throw[$Failed]];
			bracePos = findUnquotedChar[trimmed, braceOpen];
			If[bracePos === 0,
				parseKey[trimmed],
				rawName = StringTake[trimmed, bracePos - 1];
				nameLeftTrimmed = StringTrim[rawName, StartOfString ~~ space..];
				If[nameLeftTrimmed === emptyString,
					Message[FromTOON::decodeerr, "Nameless nested field group in header"];
					Throw[$Failed]];
				If[StringEndsQ[nameLeftTrimmed, space | tab],
					Message[FromTOON::decodeerr, "Whitespace not allowed before nested field group"];
					Throw[$Failed]];
				name = parseKey[nameLeftTrimmed];
				closePos = findMatchingBrace[trimmed, bracePos];
				If[closePos =!= StringLength[trimmed],
					Message[FromTOON::decodeerr, "Unexpected content after nested field group"];
					Throw[$Failed]];
				subFields = parseFieldList[StringTake[trimmed, {bracePos + 1, closePos - 1}], activeDelim, strict];
				name -> subFields],
			{entry, entries}];
		
		names = If[StringQ[#], #, #[[1]]] & /@ specs;
		If[strict && Length[DeleteDuplicates[names]] < Length[names],
			Message[FromTOON::decodeerr, "Duplicate field name in header field list"];
			Throw[$Failed]];
		
		specs]


(* Count total leaf fields in a parsed field spec list *)
countLeafFields[specs_List] :=
	Total[If[StringQ[#], 1, countLeafFields[#[[2]]]] & /@ specs]


(* §9.3: Materialize an object from parsed field specs and row cells *)
materializeRowObject[specs_List, cells_List] :=
	Module[{idx = 1, build},
		build[fieldList_List] :=
			Module[{obj = <||>, k},
				Do[
					If[StringQ[spec],
						obj[spec] = cells[[idx++]],
						k = spec[[1]];
						obj[k] = build[spec[[2]]]],
					{spec, fieldList}];
				obj];
		build[specs]]


(* §9.3: Row line disambiguation *)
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
				If[char === targetChar && !inQuotes, Return[i]];
				inQuotes = !inQuotes,
				If[char === backslash && i < len && inQuotes,
					i += 2;
					Continue[],
					If[char === targetChar && !inQuotes, Return[i]]]];
			i++];
		0]


findFirstUnquoted[line_String, targets_List, startIdx_Integer : 1] :=
	Module[{inQuotes = False, i = startIdx, len, charsList, char},
		charsList = Characters[line];
		len = Length[charsList];
		
		While[i <= len,
			char = charsList[[i]];
			
			If[char === doubleQuote,
				If[MemberQ[targets, char] && !inQuotes, Return[{i, char}]];
				inQuotes = !inQuotes,
				If[char === backslash && i < len && inQuotes,
					i += 2;
					Continue[],
					If[MemberQ[targets, char] && !inQuotes, Return[{i, char}]]]];
			i++];
		{0, Null}]


parseDelimitedValues[line_String, delimiter_String] :=
	Module[{inQuotes = False, i = 1, len = StringLength[line], charsList, 
			char, tokens = {}, lastSplit = 1, extract},
		
		charsList = Characters[line];
		extract[start_, end_] := If[start > end, emptyString, StringTake[line, {start, end}]];
		
		While[i <= len,
			char = charsList[[i]];
			
			If[char === doubleQuote,
				If[char === delimiter && !inQuotes,
					AppendTo[tokens, extract[lastSplit, i - 1]];
					lastSplit = i + 1];
				inQuotes = !inQuotes,
				If[char === backslash && i < len && inQuotes,
					i += 2;
					Continue[],
					If[char === delimiter && !inQuotes,
						AppendTo[tokens, extract[lastSplit, i - 1]];
						lastSplit = i + 1]]];
			i++];
		
		If[Length[tokens] > 0 || line =!= emptyString,
			AppendTo[tokens, extract[lastSplit, len]]];
		
		tokens]


(* ::Section:: *)
(*Package Footer*)


End[];
