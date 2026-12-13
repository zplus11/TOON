# TOON

`Taggar/TOON` is a Wolfram Language paclet that provides support for the **TOON** (Token-Oriented Object Notation) format (`toon-spec: 4.4`). It provides two functions, `ToTOON` and `FromTOON`, for converting between Wolfram Language expressions and TOON text.

## Installation

Install directly from the Wolfram Paclet Repository:

```mathematica
PacletInstall["Taggar/TOON"]
```

Once installed, load the paclet with:

```mathematica
Needs["Taggar`TOON`"]
```

## Quick start

```mathematica
<<Taggar`TOON`

data = <|"Name" -> "TOON", "Language" -> "Wolfram"|>
toon = ToTOON[data]
(* "Name: TOON\nLanguage: Wolfram" *)

FromTOON[toon]
(* <|"Name" -> "TOON", "Language" -> "Wolfram"|> *)
```

Full example:

```mathematica
<<Taggar`TOON`

data = <|"context" -> <|"task" -> "Our favorite hikes together", 
    "location" -> "Boulder", "season" -> "spring_2025"|>, 
  "friends" -> {"ana", "luis", "sam"}, 
  "hikes" -> {<|"id" -> 1, "name" -> "Blue Lake Trail", 
     "distanceKm" -> 7.5, "elevationGain" -> 320, "companion" -> "ana",
      "wasSunny" -> True|>, <|"id" -> 2, "name" -> "Ridge Overlook", 
     "distanceKm" -> 9.2, "elevationGain" -> 540, 
     "companion" -> "luis", "wasSunny" -> False|>, <|"id" -> 3, 
     "name" -> "Wildflower Loop", "distanceKm" -> 5.1, 
     "elevationGain" -> 180, "companion" -> "sam", "wasSunny" -> True|>}|>;

ToTOON[data, "Indent" -> 4, "Delimiter" -> "\t"]
```

which returns:

```text
context:
    task: Our favorite hikes together
    location: Boulder
    season: spring_2025
friends[3	]: ana	luis	sam
hikes[3	]{id	name	distanceKm	elevationGain	companion	wasSunny}:
    1	Blue Lake Trail	7.5	320	ana	true
    2	Ridge Overlook	9.2	540	luis	false
    3	Wildflower Loop	5.1	180	sam	true
```

## Options

### `ToTOON`

* `"Delimiter"` (`","` default): Document delimiter (`","`, `"\t"`, or `"|"`).
* `"Indent"` (`2` default): Positive integer number of spaces per indentation level.

### `FromTOON`

* `"Indent"` (`2` default): Positive integer number of spaces per indentation level.
* `"Strict"` (`True` default): Enables strict validation per §14 of the TOON specification. When `False`, applies the five non-strict recoveries of §14.4.

## Wolfram Language Notes (§2–§4, §13)

* **Host-type normalization (`ToTOON`)**:
  * `Association` > JSON object (insertion key order preserved).
  * `List` > JSON array.
  * `Null`, `Missing[...]`, `Infinity`, `-Infinity`, `Indeterminate`, and unrecognized expressions > `null` (with `ToTOON::unsupp` for unsupported heads).
  * `DateObject` > ISO 8601 string.
  * `Dataset` > `Normal[dataset]`.
  * `Quantity` > `<|"Quantity" -> magnitude, "Unit" -> unit|>`.
  * `Rational` `a/b` > `"a/b"` string; `Complex` `a + b I` ? `"a+bi"` string.
* **Numbers (`FromTOON`)**: Exact integers (including arbitrary-precision integers) decode as Wolfram `Integer`; decimal and scientific numbers decode as `Real` (or exact `Integer` when the decoded value is an exact integer within `2^53`).
* **Strings & Keys**: Wolfram Language strings are sequences of Unicode scalar values. `Association` preserves key insertion order and stores all string keys as ordinary entries without prototype collisions.

## Version log

**Version 0.2.0,** *on 13 December, 2026* &mdash; Decoder (`FromTOON`) implemented; encoder and decoder updated for 100% compliance with TOON Specification v4.4 (keyed tabular form, nested field groups, comment lines, `[]` empty arrays, `\uXXXX` escapes, and full strict/non-strict validation). This update is largely written by Gemini 4 Hydrogen^[1].

**v0.1.1,** *on 06 April, 2026* &mdash; Encoder 100% spec compliant (v3).

**v0.1.0,** *on 02 January, 2026* &mdash; Initial upload, encoder complete except key-folding.

## Contributions

are welcome.

[^1]: I had two options: either let this stall forever because I am no longer in a capacity to try and complete it, or have an AI agent complete it for me. I chose the latter. The code is fully verified and compliant with specification v4.4.