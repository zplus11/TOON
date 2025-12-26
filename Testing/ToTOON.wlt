BeginTestSection["ToTOON"]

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
	ToTOON[Infinity]
	,
	"null"
	,
	{ToTOON::unsupp}
]

VerificationTest[(* 4 *)
	ToTOON[1]
	,
	"1"	
]

VerificationTest[(* 5 *)
	ToTOON[1.]
	,
	"1.0"	
]

VerificationTest[(* 6 *)
	ToTOON[0]
	,
	"0"	
]

VerificationTest[(* 7 *)
	ToTOON[DateObject[{2025,  12, 25}]]
	,
	"\"2025-12-25T00:00:00\""	
]

VerificationTest[(* 8 *)
	ToTOON["special chars \" \\ \n"]
	,
	"\"special chars \\\" \\\\ \\n\""	
]

VerificationTest[(* 9 *)
	ToTOON[Range[5]]
	,
	"[5]: 1,2,3,4,5"	
]

VerificationTest[(* 10 *)
	ToTOON[{Null,  True, "x"}]
	,
	"[3]: null,true,x"	
]

VerificationTest[(* 11 *)
	ToTOON[{1.,  2.5, 10^20}]
	,
	"[3]: 1.0,2.5,100000000000000000000"	
]

VerificationTest[(* 12 *)
	ToTOON[{{},  {1}, {1,  2, 3}}]
	,
	"[3]:\n  - [0]:\n  - [1]: 1\n  - [3]: 1,2,3"	
]

VerificationTest[(* 13 *)
	ToTOON[{Association["a" -> 1],  Association["a" -> 2]}]
	,
	"[2]{a}:\n  1\n  2"	
]

VerificationTest[(* 14 *)
	ToTOON[{Association["x" -> 1,  "y" -> "t"],  Association["x" -> 2,  "a" -> "u"], Association["x" -> 3,  "y" -> "v"]}]
	,
	"[3]:\n  - x: 1\n    y: t\n  - x: 2\n    a: u\n  - x: 3\n    y: v"	
]

VerificationTest[(* 15 *)
	ToTOON[{{},  Association["z" -> 0], {{1}}, 5}]
	,
	"[4]:\n  - [0]:\n  - z: 0\n  - [1]:\n    - [1]: 1\n  - 5"	
]

VerificationTest[(* 16 *)
	ToTOON[{1,  "x", {2,  3}, Association["k" -> "v"], Null}]
	,
	"[5]:\n  - 1\n  - x\n  - [2]: 2,3\n  - k: v\n  - null"
]

VerificationTest[(* 17 *)
	ToTOON[Association["a" -> 1,  "b" -> "x y"]]
	,
	"a: 1\nb: x y"	
]

VerificationTest[(* 18 *)
	ToTOON[Association["levels" -> {{1,  {2,  {3}}},  Association["x" -> {Association["y" -> True]}]}],  "Delimiter" -> "|"]
	,
	"levels[2|]:\n  - [2|]:\n    - 1\n    [2|]:\n      - 2\n      - [1|]: 3\n  - x[1]:\n      - y: true"
]

VerificationTest[(* 19 *)
	ToTOON[Association["x" -> Association["y" -> "z"]],  "KeyFolding" -> "Safe"]
	,
	"x.y: z"	
]

VerificationTest[(* 20 *)
	ToTOON[{Association["a" -> 1],  Association["a" -> 2]},  Association["Indent" -> 1]]
	,
	ToTOON[{Association["a" -> 1],  Association["a" -> 2]},  Association["Indent" -> 1]]	
]

VerificationTest[(* 21 *)
	ToTOON[" x "]
	,
	"\" x \""	
]

VerificationTest[(* 22 *)
	ToTOON["[brackets]"]
	,
	"\"[brackets]\""	
]

EndTestSection[]
