(* ::Package:: *)

(* ::Section:: *)
(*Package Header*)


Begin["Taggar`TOON`Private`"];


(* ::Section:: *)
(*Definitions*)


decode[str_String, opts_Association] :=
	Module[
		{indentSize, strict, lines},
		
		Block[
			{$FromTOONOptions = opts, $InHeaderSpan = False},
			
			indentSize = $FromTOONOptions["Indent"];
			strict = $FromTOONOptions["Strict"]; 
			
			lines = Catch[toParsedLines[str, indentSize, strict]];
			If[lines === $Failed, Return[$Failed]];
			If[lines === {}, Return[<||>]];
			
			Catch[decodeRoot[lines, strict]]]]


(* Helper: find index of next non-blank line at or after startIdx, or 0 *)
nextNonBlankIdx[lines_List, startIdx_Integer] :=
	Module[{i = startIdx, n = Length[lines]},
		While[i <= n && lines[[i]]["isBlank"], i++];
		If[i > n, 0, i]]


(* Helper: insert key -> val into an Association, enforcing §14.3 duplicate-key error in strict mode *)
setObjectField[obj_Association, key_String, val_, strict_?BooleanQ] :=
	Module[{res = obj},
		If[strict && KeyExistsQ[res, key],
			Message[FromTOON::decodeerr, "Duplicate key: " <> key];
			Throw[$Failed]];
		res[key] = val;
		res]


(* §5: Root form discovery *)
decodeRoot[lines_List, strict_?BooleanQ] :=
	Module[{firstIdx, nonBlankCount, firstLine, content, hdr, val, nextI, trailingIdx},
		firstIdx = nextNonBlankIdx[lines, 1];
		If[firstIdx === 0, Return[<||>]];
		
		firstLine = lines[[firstIdx]];
		(* §8, §14.2: Document's first non-blank line cannot be indented *)
		If[firstLine["depth"] > 0,
			Message[FromTOON::decodeerr, "Root line cannot be indented (Line " <> ToString[firstLine["lineNum"]] <> ")"];
			Throw[$Failed]];
		
		content = firstLine["content"];
		
		(* 1. Root array header or root keyed header *)
		If[isArrayHeaderLine[content],
			hdr = parseHeader[content, strict];
			If[hdr["key"] === Null,
				{val, nextI} = If[hdr["isKeyed"],
					decodeKeyedObject[lines, firstIdx + 1, 0, hdr, strict],
					decodeArrayFromHeader[lines, firstIdx, 0, hdr, strict]];
				trailingIdx = nextNonBlankIdx[lines, nextI];
				If[trailingIdx =!= 0,
					Message[FromTOON::decodeerr, "Unexpected trailing content after root form"];
					Throw[$Failed]];
				Return[val]]];
		
		(* 2. Root empty array literal [] *)
		If[content === emptyArrayLiteral,
			trailingIdx = nextNonBlankIdx[lines, firstIdx + 1];
			If[trailingIdx =!= 0,
				Message[FromTOON::decodeerr, "Unexpected trailing content after root []"];
				Throw[$Failed]];
			Return[{}]];
		
		(* 3. Single scalar primitive at depth 0 *)
		nonBlankCount = Count[lines, KeyValuePattern["isBlank" -> False]];
		If[nonBlankCount === 1 && findUnquotedChar[content, colon] === 0,
			Return[parsePrimitive[content]]];
		
		(* 4. Root object *)
		First[decodeObject[lines, firstIdx, 0, strict, False]]]


(* §8, §14.4(5): Decode an object whose fields are expected at expectedDepth.
   allowDepthJump is True for nested object scopes, False for root and list-item sibling fields.
   Returns {assoc, nextIndex}. *)
decodeObject[lines_List, startIdx_Integer, expectedDepth_Integer, strict_?BooleanQ, allowDepthJump : (True | False) : True] :=
	Module[{result = <||>, i = startIdx, n = Length[lines], effectiveDepth = expectedDepth,
			firstNonBlank = True, line, content, hdr, arrayVal, nextI, kv, keyStr, valStr, key, childVal},
		
		While[i <= n,
			line = lines[[i]];
			
			If[line["isBlank"],
				i++; Continue[]];
			
			If[line["depth"] < expectedDepth, Break[]];
			
			If[firstNonBlank,
				firstNonBlank = False;
				If[line["depth"] > expectedDepth,
					If[strict || !allowDepthJump,
						Message[FromTOON::decodeerr, "Unexpected indentation depth at line " <> ToString[line["lineNum"]]];
						Throw[$Failed]];
					(* §14.4(5): Depth-jump recovery *)
					effectiveDepth = line["depth"]],
				(* Subsequent lines must match effectiveDepth *)
				If[line["depth"] < effectiveDepth,
					Message[FromTOON::decodeerr, "Inconsistent indentation after depth jump at line " <> ToString[line["lineNum"]]];
					Throw[$Failed]];
				If[line["depth"] > effectiveDepth,
					Message[FromTOON::decodeerr, "Over-indented line at line " <> ToString[line["lineNum"]]];
					Throw[$Failed]]];
			
			content = line["content"];
			
			If[isArrayHeaderLine[content],
				hdr = parseHeader[content, strict];
				If[hdr["key"] === Null,
					Message[FromTOON::decodeerr, "Keyless header not allowed in object field position"];
					Throw[$Failed]];
				{arrayVal, nextI} = If[hdr["isKeyed"],
					decodeKeyedObject[lines, i + 1, effectiveDepth, hdr, strict],
					decodeArrayFromHeader[lines, i, effectiveDepth, hdr, strict]];
				result = setObjectField[result, hdr["key"], arrayVal, strict];
				i = nextI;
				Continue[]];
			
			kv = Catch[splitKeyValue[content]];
			If[kv === $Failed,
				Message[FromTOON::decodeerr, "Expected key-value line (Line " <> ToString[line["lineNum"]] <> ")"];
				Throw[$Failed]];
			
			{keyStr, valStr} = kv;
			key = parseKey[keyStr];
			
			Which[
				valStr === emptyString,
					{childVal, nextI} = decodeObject[lines, i + 1, effectiveDepth + 1, strict, True];
					result = setObjectField[result, key, childVal, strict];
					i = nextI,
				valStr === emptyArrayLiteral,
					result = setObjectField[result, key, {}, strict];
					i++,
				True,
					result = setObjectField[result, key, parsePrimitive[valStr], strict];
					i++]];
		
		{result, i}]


(* Dispatch array decoding from a parsed non-keyed header *)
decodeArrayFromHeader[lines_List, headerIdx_Integer, scopeDepth_Integer, hdr_Association, strict_?BooleanQ] :=
	Module[{length = hdr["length"], delim = hdr["delimiter"], fields = hdr["fields"], inline = hdr["inline"]},
		If[fields =!= Null,
			Return[decodeTabularArray[lines, headerIdx + 1, scopeDepth, fields, delim, length, strict]]];
		
		If[inline =!= emptyString,
			Return[{decodeInlineArray[inline, delim, length, strict], headerIdx + 1}]];
		
		(* Empty [0]: with nothing after colon: in strict mode must have 0 items;
		   in non-strict mode, check if list items follow (§14.4(1)) *)
		decodeListArray[lines, headerIdx + 1, scopeDepth, delim, length, strict]]


(* §9.1: Inline primitive array *)
decodeInlineArray[content_String, delimiter_String, expectedLength_Integer, strict_?BooleanQ] :=
	Module[{tokens, values},
		If[content === emptyString,
			If[strict && expectedLength != 0,
				Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " inline values, got 0"];
				Throw[$Failed]];
			Return[{}]];
		
		tokens = parseDelimitedValues[content, delimiter];
		values = Map[parsePrimitive, tokens];
		
		If[strict && Length[values] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " values, got " <> ToString[Length[values]]];
			Throw[$Failed]];
		
		values]


(* §12: Check if any blank line lies between the first and last non-blank lines of a header span *)
checkHeaderSpanBlankLines[lines_List, firstSpanIdx_Integer, endExclusiveIdx_Integer, strict_?BooleanQ] :=
	Module[{lastSpanIdx},
		If[!strict || firstSpanIdx === 0, Return[]];
		lastSpanIdx = endExclusiveIdx - 1;
		While[lastSpanIdx >= firstSpanIdx && lines[[lastSpanIdx]]["isBlank"], lastSpanIdx--];
		If[lastSpanIdx > firstSpanIdx && AnyTrue[lines[[firstSpanIdx ;; lastSpanIdx]], #["isBlank"] &],
			Message[FromTOON::decodeerr, "Blank line not allowed inside header span"];
			Throw[$Failed]]]


(* §9.3: Tabular array decoding with nested field groups and §14.4(5) depth jump *)
decodeTabularArray[lines_List, startIdx_Integer, headerDepth_Integer, fields_List, delimiter_String, expectedLength_Integer, strict_?BooleanQ] :=
	Module[{result = {}, i = startIdx, n = Length[lines], expectedDepth = headerDepth + 1,
			effectiveDepth = headerDepth + 1, firstNonBlank = True, firstSpanIdx = 0,
			leafCount = countLeafFields[fields], line, content, tokens, values},
		
		While[i <= n,
			line = lines[[i]];
			
			If[line["isBlank"], i++; Continue[]];
			
			If[line["depth"] < expectedDepth, Break[]];
			
			If[firstNonBlank,
				If[line["depth"] > expectedDepth,
					If[strict,
						Message[FromTOON::decodeerr, "Indentation depth jump in tabular array"];
						Throw[$Failed]];
					effectiveDepth = line["depth"]],
				If[line["depth"] < effectiveDepth,
					Message[FromTOON::decodeerr, "Inconsistent indentation in tabular array"];
					Throw[$Failed]];
				If[line["depth"] > effectiveDepth,
					Message[FromTOON::decodeerr, "Over-indented line in tabular array"];
					Throw[$Failed]]];
			
			content = line["content"];
			If[!isRowLine[content, delimiter], Break[]];
			
			If[firstSpanIdx === 0, firstSpanIdx = i];
			firstNonBlank = False;
			
			tokens = parseDelimitedValues[content, delimiter];
			values = Map[parsePrimitive, tokens];
			
			(* §9.3, §14.4(1): Row width is ALWAYS checked in both strict and non-strict mode *)
			If[Length[values] != leafCount,
				Message[FromTOON::decodeerr, "Expected " <> ToString[leafCount] <> " cells in row, got " <> ToString[Length[values]]];
				Throw[$Failed]];
			
			AppendTo[result, materializeRowObject[fields, values]];
			i++];
		
		checkHeaderSpanBlankLines[lines, firstSpanIdx, i, strict];
		
		If[strict && Length[result] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " rows, got " <> ToString[Length[result]]];
			Throw[$Failed]];
		
		{result, i}]


(* §9.5: Keyed tabular object decoding *)
decodeKeyedObject[lines_List, startIdx_Integer, headerDepth_Integer, hdr_Association, strict_?BooleanQ] :=
	Module[{result = <||>, i = startIdx, n = Length[lines], expectedDepth = headerDepth + 1,
			effectiveDepth = headerDepth + 1, firstNonBlank = True, firstSpanIdx = 0,
			fields = hdr["fields"], delimiter = hdr["delimiter"], expectedLength = hdr["length"],
			leafCount, line, content, colonIdx, entryKey, rowStr, tokens, values, entryObj},
		
		leafCount = countLeafFields[fields];
		
		While[i <= n,
			line = lines[[i]];
			
			If[line["isBlank"], i++; Continue[]];
			
			If[line["depth"] < expectedDepth, Break[]];
			
			If[firstNonBlank,
				If[line["depth"] > expectedDepth,
					If[strict,
						Message[FromTOON::decodeerr, "Indentation depth jump in keyed tabular object"];
						Throw[$Failed]];
					effectiveDepth = line["depth"]],
				If[line["depth"] < effectiveDepth,
					Message[FromTOON::decodeerr, "Inconsistent indentation in keyed tabular object"];
					Throw[$Failed]];
				If[line["depth"] > effectiveDepth,
					Message[FromTOON::decodeerr, "Over-indented line in keyed tabular object"];
					Throw[$Failed]]];
			
			content = line["content"];
			colonIdx = findUnquotedChar[content, colon];
			If[colonIdx === 0,
				Message[FromTOON::decodeerr, "Expected entry row with colon in keyed tabular object"];
				Throw[$Failed]];
			
			If[firstSpanIdx === 0, firstSpanIdx = i];
			firstNonBlank = False;
			
			entryKey = parseKey[trimSP[StringTake[content, colonIdx - 1]]];
			rowStr = trimSP[StringDrop[content, colonIdx]];
			tokens = If[rowStr === emptyString, {}, parseDelimitedValues[rowStr, delimiter]];
			values = Map[parsePrimitive, tokens];
			
			If[Length[values] != leafCount,
				Message[FromTOON::decodeerr, "Expected " <> ToString[leafCount] <> " cells in entry row, got " <> ToString[Length[values]]];
				Throw[$Failed]];
			
			entryObj = materializeRowObject[fields, values];
			result = setObjectField[result, entryKey, entryObj, strict];
			i++];
		
		checkHeaderSpanBlankLines[lines, firstSpanIdx, i, strict];
		
		If[strict && Length[result] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " entries, got " <> ToString[Length[result]]];
			Throw[$Failed]];
		
		{result, i}]


(* §9.2, §9.4, §10: List-form array decoding *)
decodeListArray[lines_List, startIdx_Integer, headerDepth_Integer, delimiter_String, expectedLength_Integer, strict_?BooleanQ] :=
	Module[{result = {}, i = startIdx, n = Length[lines], expectedDepth = headerDepth + 1,
			effectiveDepth = headerDepth + 1, firstNonBlank = True, firstSpanIdx = 0,
			line, content, itemContent, itemVal, nextI},
		
		While[i <= n,
			line = lines[[i]];
			
			If[line["isBlank"], i++; Continue[]];
			
			If[line["depth"] < expectedDepth, Break[]];
			
			If[firstNonBlank,
				If[line["depth"] > expectedDepth,
					If[strict,
						Message[FromTOON::decodeerr, "Indentation depth jump in list array"];
						Throw[$Failed]];
					effectiveDepth = line["depth"]],
				If[line["depth"] < effectiveDepth,
					Message[FromTOON::decodeerr, "Inconsistent indentation in list array"];
					Throw[$Failed]];
				If[line["depth"] > effectiveDepth,
					Message[FromTOON::decodeerr, "Over-indented line in list array"];
					Throw[$Failed]]];
			
			content = line["content"];
			If[!(content === listItemMarker || StringStartsQ[content, listItemPrefix]),
				Break[]];
			
			If[firstSpanIdx === 0, firstSpanIdx = i];
			firstNonBlank = False;
			
			If[content === listItemMarker,
				AppendTo[result, <||>];
				i++;
				Continue[]];
			
			itemContent = trimSP[StringDrop[content, 2]];
			{itemVal, nextI} = decodeListItem[lines, i, effectiveDepth, itemContent, strict];
			AppendTo[result, itemVal];
			i = nextI];
		
		checkHeaderSpanBlankLines[lines, firstSpanIdx, i, strict];
		
		If[strict && Length[result] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " items, got " <> ToString[Length[result]]];
			Throw[$Failed]];
		
		{result, i}]


(* Decode a single list item whose hyphen line is at itemDepth *)
decodeListItem[lines_List, lineIdx_Integer, itemDepth_Integer, itemContent_String, strict_?BooleanQ] :=
	Module[{hdr, val, nextI, objItem, kv, keyStr, valStr, key, siblingObj, finalI},
		(* 1. Bare [] empty inner array *)
		If[itemContent === emptyArrayLiteral,
			Return[{{}, lineIdx + 1}]];
		
		(* 2. Array or keyed header on hyphen line *)
		If[isArrayHeaderLine[itemContent],
			hdr = parseHeader[itemContent, strict];
			If[hdr["key"] === Null,
				(* §6, §9.4: Keyless header on hyphen line is the list item itself (no fields/keyed allowed) *)
				If[hdr["fields"] =!= Null || hdr["isKeyed"],
					Message[FromTOON::decodeerr, "Keyless fields-bearing header not allowed as list item"];
					Throw[$Failed]];
				Return[decodeArrayFromHeader[lines, lineIdx, itemDepth, hdr, strict]]];
			
			(* §10: Keyed first field stands at itemDepth + 1, so its scope content is at itemDepth + 2 *)
			{val, nextI} = If[hdr["isKeyed"],
				decodeKeyedObject[lines, lineIdx + 1, itemDepth + 1, hdr, strict],
				decodeArrayFromHeader[lines, lineIdx, itemDepth + 1, hdr, strict]];
			objItem = <|hdr["key"] -> val|>;
			{siblingObj, finalI} = decodeObject[lines, nextI, itemDepth + 1, strict, False];
			Return[{mergeObjectFields[objItem, siblingObj, strict], finalI}]];
		
		(* 3. Key-value first field of a list-item object *)
		kv = Catch[splitKeyValue[itemContent]];
		If[kv =!= $Failed,
			{keyStr, valStr} = kv;
			key = parseKey[keyStr];
			objItem = <||>;
			Which[
				valStr === emptyString,
					{val, nextI} = decodeObject[lines, lineIdx + 1, itemDepth + 2, strict, True];
					objItem[key] = val,
				valStr === emptyArrayLiteral,
					objItem[key] = {};
					nextI = lineIdx + 1,
				True,
					objItem[key] = parsePrimitive[valStr];
					nextI = lineIdx + 1];
			{siblingObj, finalI} = decodeObject[lines, nextI, itemDepth + 1, strict, False];
			Return[{mergeObjectFields[objItem, siblingObj, strict], finalI}]];
		
		(* 4. Primitive scalar list item *)
		{parsePrimitive[itemContent], lineIdx + 1}]


mergeObjectFields[base_Association, extra_Association, strict_?BooleanQ] :=
	Module[{res = base},
		Scan[
			(res = setObjectField[res, #[[1]], #[[2]], strict]) &,
			Normal[extra]];
		res]


(* ::Section:: *)
(*Package Footer*)


End[];
