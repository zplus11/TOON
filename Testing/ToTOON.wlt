BeginTestSection["ToTOON"]

(* ::Text:: *)
(*Primitives & Host-Type Normalization (§2, §3)*)

VerificationTest[(* 1 *)
	ToTOON[Null]
	,
	"null"
]

VerificationTest[(* 2 *)
	ToTOON[True]
	,
	"true"
]

VerificationTest[(* 3 *)
	ToTOON[False]
	,
	"false"
]

VerificationTest[(* 4 *)
	ToTOON[Infinity]
	,
	"null"
	,
	{ToTOON::unsupp}
]

VerificationTest[(* 5 *)
	ToTOON[-Infinity]
	,
	"null"
	,
	{ToTOON::unsupp}
]

VerificationTest[(* 6 *)
	ToTOON[Indeterminate]
	,
	"null"
	,
	{ToTOON::unsupp}
]

VerificationTest[(* 7 *)
	ToTOON[Missing["NotAvailable"]]
	,
	"null"
]

VerificationTest[(* 8 *)
	ToTOON[1]
	,
	"1"
]

VerificationTest[(* 9 *)
	ToTOON[1.]
	,
	"1"
]

VerificationTest[(* 10 *)
	ToTOON[0]
	,
	"0"
]

VerificationTest[(* 11 *)
	ToTOON[-0.]
	,
	"0"
]

VerificationTest[(* 12 *)
	ToTOON[0.000001]
	,
	"0.000001"
]

VerificationTest[(* 13 *)
	ToTOON[10.^21]
	,
	"1e+21"
]

VerificationTest[(* 14 *)
	ToTOON[10.^-7]
	,
	"1e-7"
]

VerificationTest[(* 15 *)
	ToTOON[0.30000000000000004]
	,
	"0.30000000000000004"
]

VerificationTest[(* 16 *)
	ToTOON[1/3]
	,
	"1/3"
]

VerificationTest[(* 17 *)
	ToTOON[2 + 3 I]
	,
	"\"2+3i\""
]

VerificationTest[(* 18 *)
	ToTOON[DateObject[{2025, 12, 25}]]
	,
	"\"2025-12-25T00:00:00\""
]

VerificationTest[(* 19 *)
	ToTOON[Quantity[5, "Meters"]]
	,
	"Quantity: 5\nUnit: Meters"
]

VerificationTest[(* 20 *)
	ToTOON[Dataset[{<|"a" -> 1|>, <|"a" -> 2|>}]]
	,
	"[2]{a}:\n  1\n  2"
]

(* ::Text:: *)
(*Strings, Quoting & Escaping (§7)*)

VerificationTest[(* 21 *)
	ToTOON["special chars \" \\ \n"]
	,
	"\"special chars \\\" \\\\ \\n\""
]

VerificationTest[(* 22 *)
	ToTOON["a" <> FromCharacterCode[4] <> FromCharacterCode[31] <> "b"]
	,
	"\"a\\u0004\\u001fb\""
]

VerificationTest[(* 23 *)
	ToTOON[" x "]
	,
	"\" x \""
]

VerificationTest[(* 24 *)
	ToTOON["[brackets]"]
	,
	"\"[brackets]\""
]

VerificationTest[(* 25 *)
	ToTOON["#comment"]
	,
	"\"#comment\""
]

VerificationTest[(* 26 *)
	ToTOON[FromCharacterCode[16^^FEFF] <> "8"]
	,
	"\"" <> FromCharacterCode[16^^FEFF] <> "8\""
]

VerificationTest[(* 27 *)
	ToTOON[<|"k" -> FromCharacterCode[16^^FEFF] <> "8"|>]
	,
	"k: " <> FromCharacterCode[16^^FEFF] <> "8"
]

(* ::Text:: *)
(*Objects, Arrays, Tabular & Keyed Tabular Forms (§8, §9, §10)*)

VerificationTest[(* 28 *)
	ToTOON[<||>]
	,
	""
]

VerificationTest[(* 29 *)
	ToTOON[{}]
	,
	"[]"
]

VerificationTest[(* 30 *)
	ToTOON[<|"tags" -> {}, "meta" -> <||>|>]
	,
	"tags: []\nmeta:"
]

VerificationTest[(* 31 *)
	ToTOON[Range[5]]
	,
	"[5]: 1,2,3,4,5"
]

VerificationTest[(* 32 *)
	ToTOON[{Null, True, "x"}]
	,
	"[3]: null,true,x"
]

VerificationTest[(* 33 *)
	ToTOON[{1., 2.5, 10^20}]
	,
	"[3]: 1,2.5,100000000000000000000"
]

VerificationTest[(* 34 *)
	ToTOON[{{}, {1}, {1, 2, 3}}]
	,
	"[3]:\n  - [0]:\n  - [1]: 1\n  - [3]: 1,2,3"
]

VerificationTest[(* 35 *)
	ToTOON[{Association["a" -> 1], Association["a" -> 2]}]
	,
	"[2]{a}:\n  1\n  2"
]

VerificationTest[(* 36 *)
	ToTOON[{<|"id" -> 1, "geo" -> <|"lat" -> 1.5, "lon" -> 2.5|>|>, <|"id" -> 2, "geo" -> <|"lon" -> 4, "lat" -> 3|>|>}]
	,
	"[2]{id,geo{lat,lon}}:\n  1,1.5,2.5\n  2,3,4"
]

VerificationTest[(* 37 *)
	ToTOON[{Association["x" -> 1, "y" -> "t"], Association["x" -> 2, "a" -> "u"], Association["x" -> 3, "y" -> "v"]}]
	,
	"[3]:\n  - x: 1\n    y: t\n  - x: 2\n    a: u\n  - x: 3\n    y: v"
]

VerificationTest[(* 38 *)
	ToTOON[{{}, Association["z" -> 0], {{1}}, 5, <||>}]
	,
	"[5]:\n  - [0]:\n  - z: 0\n  - [1]:\n    - [1]: 1\n  - 5\n  -"
]

VerificationTest[(* 39 *)
	ToTOON[{1, "x", {2, 3}, Association["k" -> "v"], Null}]
	,
	"[5]:\n  - 1\n  - x\n  - [2]: 2,3\n  - k: v\n  - null"
]

VerificationTest[(* 40 *)
	ToTOON[Association["a" -> 1, "b" -> "x y"]]
	,
	"a: 1\nb: x y"
]

VerificationTest[(* 41 *)
	ToTOON[Association["levels" -> {{1, {2, {3}}}, Association["x" -> {Association["y" -> True]}]}], "Delimiter" -> "|"]
	,
	"levels[2|]:\n  - [2|]:\n    - 1\n    - [2|]:\n      - 2\n      - [1|]: 3\n  - x[1|]{y}:\n      true"
]

VerificationTest[(* 42 *)
	ToTOON[Association["alice" -> Association["age" -> 30, "city" -> "Berlin"], "bob" -> Association["age" -> 25, "city" -> "Oslo"]]]
	,
	"[2:]{age,city}:\n  alice: 30,Berlin\n  bob: 25,Oslo"
]

VerificationTest[(* 43 *)
	ToTOON[{Association["a" -> 1], Association["a" -> 2]}, "Indent" -> 1]
	,
	"[2]{a}:\n 1\n 2"
]

(* ::Text:: *)
(*Argument & Option Validation*)

VerificationTest[(* 44 *)
	ToTOON[]
	,
	$Failed
	,
	{ToTOON::argx}
]

VerificationTest[(* 45 *)
	ToTOON[<|"a" -> 1|>, "Delimiter" -> ";"]
	,
	$Failed
	,
	{ToTOON::badopt}
]

VerificationTest[(* 46 *)
	ToTOON[<|"a" -> 1|>, "Indent" -> 0]
	,
	$Failed
	,
	{ToTOON::badopt}
]

EndTestSection[]
