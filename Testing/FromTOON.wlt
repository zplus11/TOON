BeginTestSection["FromTOON"]

(* ::Text:: *)
(*Root Forms & Comments (§5, §5.1)*)

VerificationTest[(* 1 *)
	FromTOON[""]
	,
	<||>
]

VerificationTest[(* 2 *)
	FromTOON["\n# comment\n\n  # indented comment\n"]
	,
	<||>
]

VerificationTest[(* 3 *)
	FromTOON["[]"]
	,
	{}
]

VerificationTest[(* 4 *)
	FromTOON["hello"]
	,
	"hello"
]

VerificationTest[(* 5 *)
	FromTOON["42"]
	,
	42
]

VerificationTest[(* 6 *)
	FromTOON["\"42\""]
	,
	"42"
]

VerificationTest[(* 7 *)
	FromTOON["[3]: 1,true,x"]
	,
	{1, True, "x"}
]

VerificationTest[(* 8 *)
	FromTOON["# header\n[2]{id,name}:\n  # row 1\n  1,Ada\n# outdented\n  2,Bob"]
	,
	{<|"id" -> 1, "name" -> "Ada"|>, <|"id" -> 2, "name" -> "Bob"|>}
]

VerificationTest[(* 9 *)
	FromTOON["# \"unterminated\na: 1"]
	,
	<|"a" -> 1|>
]

(* ::Text:: *)
(*Numbers, Literals, Strings & Keys (§4, §7)*)

VerificationTest[(* 10 *)
	FromTOON["a: 1.5000\nb: -1E+03\nc: 0e1\nd: -0.0\ne: 3E-02"]
	,
	<|"a" -> 1.5, "b" -> -1000, "c" -> 0, "d" -> 0, "e" -> 0.03|>
]

VerificationTest[(* 11 *)
	FromTOON["a: 05\nb: .5\nc: 1.\nd: +1\ne: Infinity\nf: NaN\ng: 0x10\nh: 1_000"]
	,
	<|"a" -> "05", "b" -> ".5", "c" -> "1.", "d" -> "+1", "e" -> "Infinity", "f" -> "NaN", "g" -> "0x10", "h" -> "1_000"|>
]

VerificationTest[(* 12 *)
	FromTOON["\"a\\u0004\\u0041\\n\\t\\\\\\\"\""]
	,
	"a" <> FromCharacterCode[4] <> "A\n\t\\\""
]

VerificationTest[(* 13 *)
	FromTOON[": 1\nfoo-bar: 2\n__proto__: 3\n\"a:b\"[2]: 4,5"]
	,
	<|"" -> 1, "foo-bar" -> 2, "__proto__" -> 3, "a:b" -> {4, 5}|>
]

(* ::Text:: *)
(*Objects, Arrays, Tabular, Keyed Tabular & List Items (§8, §9, §10)*)

VerificationTest[(* 14 *)
	FromTOON["a: []\nb:\nc[0]:\nd[2]:\n  - []\n  -"]
	,
	<|"a" -> {}, "b" -> <||>, "c" -> {}, "d" -> {{}, <||>}|>
]

VerificationTest[(* 15 *)
	FromTOON["orders[2]{id,customer{name,country},total}:\n  1,Ada,DK,99\n  2,Bob,UK,149"]
	,
	<|"orders" -> {<|"id" -> 1, "customer" -> <|"name" -> "Ada", "country" -> "DK"|>, "total" -> 99|>, <|"id" -> 2, "customer" -> <|"name" -> "Bob", "country" -> "UK"|>, "total" -> 149|>}|>
]

VerificationTest[(* 16 *)
	FromTOON["[2:]{age,city}:\n  alice: 30,Berlin\n  bob: 25,Oslo"]
	,
	<|"alice" -> <|"age" -> 30, "city" -> "Berlin"|>, "bob" -> <|"age" -> 25, "city" -> "Oslo"|>|>
]

VerificationTest[(* 17 *)
	FromTOON["items[1]:\n  - users[2:]{role}:\n      alice: admin\n      bob: user\n    active: true"]
	,
	<|"items" -> {<|"users" -> <|"alice" -> <|"role" -> "admin"|>, "bob" -> <|"role" -> "user"|>|>, "active" -> True|>}|>
]

(* ::Text:: *)
(*Delimiters & Whitespace (§11, §12)*)

VerificationTest[(* 18 *)
	FromTOON[FromCharacterCode[16^^FEFF] <> "a: 1\r\nb[2|]: x | y \r\nc[2\t]: 1\t2"]
	,
	<|"a" -> 1, "b" -> {"x", "y"}, "c" -> {1, 2}|>
]

VerificationTest[(* 19 *)
	FromTOON["a: " <> FromCharacterCode[16^^00A0] <> "v\nb: v\t"]
	,
	<|"a" -> FromCharacterCode[16^^00A0] <> "v", "b" -> "v\t"|>
]

(* ::Text:: *)
(*Strict Validation Errors (§14.1 - §14.3)*)

VerificationTest[(* 20 *)
	FromTOON["tags[2]: a,b,c"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 21 *)
	FromTOON["items[1]{a,b}:\n  1"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 22 *)
	FromTOON["val: \"a\\x\""]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 23 *)
	FromTOON["val: \"\\uD83D\\uDE00\""]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 24 *)
	FromTOON["k: \"a\"x"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 25 *)
	FromTOON["foo [2]: 1,2"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 26 *)
	FromTOON["a[2:]:"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 27 *)
	FromTOON["a[1]{x,x}:\n  1,2"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 28 *)
	FromTOON["name: Ada\n\"name\": Bob"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 29 *)
	FromTOON["a:\n\tb: 1"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 30 *)
	FromTOON["items[2]:\n  - a\n\n  - b"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 31 *)
	FromTOON["[1]: x\ny: 1"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 32 *)
	FromTOON["\t# not a comment\na: 1"]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

(* ::Text:: *)
(*Non-Strict Recoveries (§14.4)*)

VerificationTest[(* 33 *)
	FromTOON["tags[2]: a,b,c", "Strict" -> False]
	,
	<|"tags" -> {"a", "b", "c"}|>
]

VerificationTest[(* 34 *)
	FromTOON["a: 1\nb: 2\na: 3", "Strict" -> False]
	,
	<|"a" -> 3, "b" -> 2|>
]

VerificationTest[(* 35 *)
	FromTOON["a:\n\tb: 1", "Strict" -> False]
	,
	<|"a" -> <|"b" -> 1|>|>
]

VerificationTest[(* 36 *)
	FromTOON["items[2]:\n  - a\n\n  - b", "Strict" -> False]
	,
	<|"items" -> {"a", "b"}|>
]

VerificationTest[(* 37 *)
	FromTOON["a:\n    b: 1\n    c: 2", "Strict" -> False]
	,
	<|"a" -> <|"b" -> 1, "c" -> 2|>|>
]

VerificationTest[(* 38 *)
	FromTOON["items[1]:\n  - a: 1\n      b: 2", "Strict" -> False]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

VerificationTest[(* 39 *)
	FromTOON["items[1]{a,b}:\n  1", "Strict" -> False]
	,
	$Failed
	,
	{FromTOON::decodeerr}
]

(* ::Text:: *)
(*Argument, Option & Round-Trip Checks*)

VerificationTest[(* 40 *)
	FromTOON[]
	,
	$Failed
	,
	{FromTOON::argx}
]

VerificationTest[(* 41 *)
	FromTOON[123]
	,
	$Failed
	,
	{FromTOON::strreq}
]

VerificationTest[(* 42 *)
	FromTOON["a: 1", "Indent" -> 0]
	,
	$Failed
	,
	{FromTOON::badopt}
]

VerificationTest[(* 43 *)
	FromTOON["a: 1", "Strict" -> "yes"]
	,
	$Failed
	,
	{FromTOON::badopt}
]

VerificationTest[(* 44 *)
	With[{data = <|
		"users" -> <|"alice" -> <|"age" -> 30, "meta" -> <|"active" -> True|>|>, "bob" -> <|"age" -> 25, "meta" -> <|"active" -> False|>|>|>,
		"tags" -> {"a", "b,c", "#hash", "-dash"},
		"empty" -> {},
		"nested" -> {{1, 2}, <|"x" -> Null, "y" -> 1.5|>, <||>}
	|>},
		FromTOON[ToTOON[data, "Delimiter" -> "|", "Indent" -> 4], "Indent" -> 4] === data]
	,
	True
]

EndTestSection[]
