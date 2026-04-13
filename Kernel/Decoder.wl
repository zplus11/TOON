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
		{indentSize, strict, lines},
		
		Block[
			{$FromTOONOptions = opts},
			
			indentSize = $FromTOONOptions["Indent"];
			strict = $FromTOONOptions["Strict"]; 
			
			lines = Catch[toParsedLines[str, indentSize, strict]];
			If[lines === $Failed, Return[$Failed]];
			If[lines === {}, Return[<||>]];
			
			Catch[decodeValue[lines]]
		]
	]


decodeValue[lines_List] :=
	Module[{strict, nonBlankLines, firstLine, headerInfo, lineContent, kv},
		(* Fetch strict mode from your existing environment variable *)
		strict = Lookup[$FromTOONOptions, "Strict", True];
		
		nonBlankLines = Select[lines, !#["isBlank"] &];
		If[Length[nonBlankLines] === 0, Return[<||>]];
		
		firstLine = First[nonBlankLines];
		headerInfo = parseHeader[firstLine["content"]];
		
		(* root array check *)
		If[headerInfo =!= Null && headerInfo[[1]] === Null,
			Return[decodeArray[lines, 1, 0, headerInfo, strict]]];
			
		(* single primitive check *)
		If[Length[nonBlankLines] === 1,
			lineContent = firstLine["content"];
			kv = Catch[splitKeyValue[lineContent]];
			If[kv === $Failed,
				If[headerInfo === Null, Return[parsePrimitive[lineContent]]]]];
				
		(* Fallback to root object *)
		decodeObject[lines, 1, 0, strict]]


decodeObject[lines_List, startIdx_Integer, parentDepth_Integer, strict_?BooleanQ] :=
	Module[{result = <||>, i = startIdx, expectedDepth, line, content, headerInfo, 
	        key, length, delim, fields, arrayVal, nextI, keyStr, valStr, kv},
	        
		expectedDepth = If[startIdx == 1, parentDepth, parentDepth + 1];
		
		While[i <= Length[lines],
			line = lines[[i]];
			
			If[line["isBlank"], i++; Continue[]];
			If[line["depth"] < expectedDepth, Break[]];
			If[line["depth"] > expectedDepth, i++; Continue[]];
			
			content = line["content"];
			headerInfo = parseHeader[content];
			
			If[headerInfo =!= Null,
				{key, length, delim, fields} = headerInfo;
				If[key =!= Null,
					{arrayVal, nextI} = decodeArrayFromHeader[lines, i, line["depth"], headerInfo, strict];
					result[key] = arrayVal;
					i = nextI;
					Continue[]]];
					
			kv = Catch[splitKeyValue[content]];
			If[kv === $Failed,
				If[strict,
					Message[FromTOON::decodeerr, "Invalid key-value line"];
					Throw[$Failed]];
				i++; Continue[]];
				
			{keyStr, valStr} = kv;
			key = parseKey[keyStr];
			
			If[valStr === "",
				result[key] = decodeObject[lines, i + 1, line["depth"], strict];
				i++;
				While[i <= Length[lines] && lines[[i]]["depth"] > line["depth"], i++];
			,
				result[key] = parsePrimitive[valStr];
				i++;]];
				
		result]


decodeArrayFromHeader[lines_List, headerIdx_Integer, headerDepth_Integer, headerInfo_List, strict_?BooleanQ] :=
	Module[{key, length, delimiter, fields, headerLine, inlineContent, kv},
		{key, length, delimiter, fields} = headerInfo;
		headerLine = lines[[headerIdx]]["content"];
		
		kv = Catch[splitKeyValue[headerLine]];
		inlineContent = If[kv === $Failed, "", kv[[2]]];
		
		If[inlineContent =!= "" || (fields === Null && length === 0),
			Return[{decodeInlineArray[inlineContent, delimiter, length, strict], headerIdx + 1}]];
			
		If[fields =!= Null,
			decodeTabularArray[lines, headerIdx + 1, headerDepth, fields, delimiter, length, strict]
		,
			decodeListArray[lines, headerIdx + 1, headerDepth, delimiter, length, strict]]]


decodeArray[lines_List, startIdx_Integer, parentDepth_Integer, headerInfo_List, strict_?BooleanQ] :=
	First[decodeArrayFromHeader[lines, startIdx, parentDepth, headerInfo, strict]]


decodeInlineArray[content_String, delimiter_String, expectedLength_Integer, strict_?BooleanQ] :=
	Module[{tokens, values},
		If[content === "" && expectedLength === 0, Return[{}]];
		
		tokens = parseDelimitedValues[content, delimiter];
		values = Map[parsePrimitive, tokens];
		
		If[strict && Length[values] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " values, but got " <> ToString[Length[values]]];
			Throw[$Failed]];
			
		values]


decodeTabularArray[lines_List, startIdx_Integer, headerDepth_Integer, fields_List, delimiter_String, expectedLength_Integer, strict_?BooleanQ] :=
	Module[{result = {}, i = startIdx, rowDepth = headerDepth + 1, line, content, tokens, values, obj},
		While[i <= Length[lines],
			line = lines[[i]];
			
			If[line["isBlank"],
				If[strict,
					If[line["depth"] >= rowDepth,
						Message[FromTOON::decodeerr, "Blank lines not allowed inside arrays"];
						Throw[$Failed],
						Break[]],
					i++; Continue[]]];
					
			If[line["depth"] < rowDepth, Break[]];
			If[line["depth"] > rowDepth, Break[]];
			
			content = line["content"];
			
			If[isRowLine[content, delimiter],
				tokens = parseDelimitedValues[content, delimiter];
				values = Map[parsePrimitive, tokens];
				
				If[strict && Length[values] != Length[fields],
					Message[FromTOON::decodeerr, "Expected " <> ToString[Length[fields]] <> " values in row, but got " <> ToString[Length[values]]];
					Throw[$Failed]];
					
				obj = AssociationThread[
					Take[fields, Min[Length[fields], Length[values]]],
					Take[values, Min[Length[fields], Length[values]]]];
					
				AppendTo[result, obj];
				i++;
			,
				Break[]]];
				
		If[strict && Length[result] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " rows, but got " <> ToString[Length[result]]];
			Throw[$Failed]];
			
		{result, i}]


decodeListArray[lines_List, startIdx_Integer, headerDepth_Integer, delimiter_String, expectedLength_Integer, strict_?BooleanQ] :=
	Module[{result = {}, i = startIdx, itemDepth = headerDepth + 1, line, content, itemContent, itemHeader,
			key, length, itemDelim, fields, colonIdx, inlinePart, itemVal, itemObj, arrayVal, nextI,
			fieldLine, fieldContent, fieldHeader, fieldKey, fieldLength, fieldDelim, fieldFields, fieldVal,
			fieldKeyStr, fieldValueStr, nested, kv, objItem},
			
		While[i <= Length[lines],
			line = lines[[i]];
			
			If[line["isBlank"],
				If[strict,
					If[line["depth"] >= itemDepth,
						Message[FromTOON::decodeerr, "Blank lines not allowed inside arrays"];
						Throw[$Failed],
						Break[]],
					i++; Continue[]]];
					
			If[line["depth"] < itemDepth, Break[]];
			
			content = line["content"];
			If[!StringStartsQ[content, "- "], Break[]];
			
			itemContent = StringTrim[StringDrop[content, 2]];
			itemHeader = parseHeader[itemContent];
			
			If[itemHeader =!= Null,
				{key, length, itemDelim, fields} = itemHeader;
				If[key === Null,
					colonIdx = findUnquotedChar[itemContent, ":"];
					If[colonIdx > 0,
						inlinePart = StringTrim[StringDrop[itemContent, colonIdx]];
						If[inlinePart =!= "" || length == 0,
							itemVal = decodeInlineArray[inlinePart, itemDelim, length, strict];
							AppendTo[result, itemVal];
							i++;
							Continue[]]]
				,
					itemObj = <||>;
					{arrayVal, nextI} = decodeArrayFromHeader[lines, i, line["depth"], itemHeader, strict];
					itemObj[key] = arrayVal;
					
					i = nextI;
					While[i <= Length[lines] && lines[[i]]["depth"] == line["depth"] + 1,
						fieldLine = lines[[i]];
						If[fieldLine["isBlank"], i++; Continue[]];
						
						fieldContent = fieldLine["content"];
						fieldHeader = parseHeader[fieldContent];
						
						If[fieldHeader =!= Null && fieldHeader[[1]] =!= Null,
							{fieldKey, fieldLength, fieldDelim, fieldFields} = fieldHeader;
							{fieldVal, nextI} = decodeArrayFromHeader[lines, i, fieldLine["depth"], fieldHeader, strict];
							itemObj[fieldKey] = fieldVal;
							i = nextI;
							Continue[]];
							
						kv = Catch[splitKeyValue[fieldContent]];
						If[kv =!= $Failed,
							{fieldKeyStr, fieldValueStr} = kv;
							fieldKey = parseKey[fieldKeyStr];
							If[fieldValueStr === "",
								itemObj[fieldKey] = decodeObject[lines, i + 1, fieldLine["depth"], strict];
								i++;
								While[i <= Length[lines] && lines[[i]]["depth"] > fieldLine["depth"], i++];
							,
								itemObj[fieldKey] = parsePrimitive[fieldValueStr];
								i++];
						,
							Break[]];
					];
					AppendTo[result, itemObj];
					Continue[]]];
					
			kv = Catch[splitKeyValue[itemContent]];
			If[kv =!= $Failed,
				objItem = <||>;
				{fieldKeyStr, fieldValueStr} = kv;
				key = parseKey[fieldKeyStr];
				
				If[fieldValueStr === "",
					nested = decodeObject[lines, i + 1, line["depth"] + 1, strict];
					objItem[key] = nested;
					i++;
					While[i <= Length[lines] && lines[[i]]["depth"] > line["depth"] + 1, i++];
				,
					objItem[key] = parsePrimitive[fieldValueStr];
					i++];
					
				While[i <= Length[lines] && lines[[i]]["depth"] == line["depth"] + 1,
					fieldLine = lines[[i]];
					If[fieldLine["isBlank"], i++; Continue[]];
					
					fieldContent = fieldLine["content"];
					fieldHeader = parseHeader[fieldContent];
					
					If[fieldHeader =!= Null && fieldHeader[[1]] =!= Null,
						{fieldKey, fieldLength, fieldDelim, fieldFields} = fieldHeader;
						{fieldVal, nextI} = decodeArrayFromHeader[lines, i, fieldLine["depth"], fieldHeader, strict];
						objItem[fieldKey] = fieldVal;
						i = nextI;
						Continue[]];
						
					kv = Catch[splitKeyValue[fieldContent]];
					If[kv =!= $Failed,
						{fieldKeyStr, fieldValueStr} = kv;
						fieldKey = parseKey[fieldKeyStr];
						
						If[fieldValueStr === "",
							objItem[fieldKey] = decodeObject[lines, i + 1, fieldLine["depth"], strict];
							i++;
							While[i <= Length[lines] && lines[[i]]["depth"] > fieldLine["depth"], i++];
						,
							objItem[fieldKey] = parsePrimitive[fieldValueStr];
							i++];
					,
						Break[]];
				];
				AppendTo[result, objItem];
			,
				If[itemContent === "",
					AppendTo[result, <||>];
				,
					AppendTo[result, parsePrimitive[itemContent]];];
				i++;];
		];
		
		If[strict && Length[result] != expectedLength,
			Message[FromTOON::decodeerr, "Expected " <> ToString[expectedLength] <> " items, but got " <> ToString[Length[result]]];
			Throw[$Failed]];
			
		{result, i}]


(* ::Section:: *)
(*Package Footer*)


End[];
