# Reporting the use of features that are not yet standard

Requested by the user on 2026-12-27, implemented on 2026-12-29 (section 9).

## 1. Purpose

The strict Ada front end will get features that are proposed in Ada Issues (AIs) of the ARG, such
as optional objects (AI22-0152-1), before they are in the Ada Reference Manual. A user wants to
know that a program depends on such a feature, and how far the AI is on its way to the standard.

## 2. Status of an AI

The first `!status` line in the header of an AI counts, since it is the furthest that the AI has
gone; there can be others after it. For AI22-* these are the possible values, from the lowest to
the highest:

| Shown as | `!status` line | In the index of the ARG | Meaning |
|---|---|---|---|
| Proto | `work item` | Work Item | the ARG has started to work on it |
| ARG | `ARG Approved` | ARG Approved | approved by the ARG, to be forwarded to WG9 |
| Ada2Y | `WG9 Approved` | WG9 Approved | approved by WG9, the Ada working group of ISO SC22, so on its way into the next standard |
| Ada2Y | `Revision-202Y` | Revision of Ada 2022 | equivalent to WG9 Approved; the wording is already in the online Ada 202Y RM |
| Ada22 | `Amendment 1-2022` | Amendment 1 for Ada 2022 | in the first Amendment, so effectively part of Ada 2022 |

"No Action", "Deleted" and "Received" have no level, as no feature should come from such an AI.

A value that is not in this list must stop the script that makes the table (section 3), so that
someone decides what it means, rather than be taken for one of the four.

## 3. The table

A package only for this purpose, for example `PSC.Ada_Issues` in `semantics/`, has in its body a
constant table with the number, title and status of each AI for which the front end has a
feature. It also gives the date of the last refresh, since the status can be out of date.

A script (`build/make_ada_issues.py`, say) reads the AIs from the ARG website and rewrites the
table. It is run by hand from time to time, and the result is reviewed and committed. A build
never needs the network.

## 4. Logging a use

    type AI_Status is (Proto, ARG, Ada2Y, Ada22);

    procedure Log_Use (AI : String; Pos : Source_Position);

* The parser calls it for new syntax, and the semantic phase for what only it can recognize.
* If the status is `Ada22`, nothing is reported.
* If the status is lower than the level that the user requires, it is an error, and the exit
  status is 1. Otherwise it is a warning.
* The first warning of a run is followed by a line that tells how to turn the
  warnings off.
* By default only the first use of each AI is reported; with a flag, every use.
* An AI that is not in the table is a mistake in the compiler: an internal error, not silence.

For example (the status is invented):

    main.adb:12:9: Warning: optional objects are not yet standard Ada (AI22-0152-1, status Proto)
    main.adb:12:9: Info: use -allow-status proto to turn off warnings of this kind
    main.adb:12:9: Error: optional objects (AI22-0152-1) have status Proto, but ARG is required

## 5. Flags (names to be decided)

| Flag | Meaning |
|---|---|
| `-require-status proto\|arg\|ada2y\|ada22` | the lowest level that is allowed; `proto` is the default, which allows everything |
| `-allow-status proto\|arg\|ada2y` | no warnings for AIs that have at least this status; `proto` turns off all of them |
| `-all-ai-uses` | report every use, not only the first of each AI |

They would be handled in `PSC.Syntax`, next to `-share` and `-all-errors`.

## 6. Points to watch

* **The run-time library.** Uses in `lib/ada_rts` are not the user's and are not reported.
  `Is_In_Library` in `PSC.Trees.Semantics.Strict_Ada` recognizes these files by name. The use of
  a *library unit* that comes from an AI is the user's, at the `with` clause.
* **The same place twice.** Trees are copied for generic instances and visited again, so uses
  are remembered by AI and position.
* **Errors are not limited to the first use of an AI in a way that hides others:** each AI below
  the required level gives at least one error.
* **Trial analysis.** `PSC.Messages` can capture messages and drop them (`Begin_Trial`). A use
  that is logged during a trial must not count as reported if its message is dropped.
* **Corrections.** Many AIs correct or clarify the RM rather than add a feature. Only those that
  let the front end accept a program that Ada 2022 does not allow need a call.

## 7. Steps, when it is started

1. The package with the table, the script, and the flags.
2. `Log_Use`, with calls for features that are there already. The AIs that the sources and notes
   mention have to be looked at one by one.
3. Tests in `testsuite/Ada2Y`: first use, every use, each required level, a generic with two
   instances, and a use within the library.
4. From then on, each plan for a feature that comes from an AI names it, and its step adds the
   table entry and the call.

## 8. Decisions

* 2026-12-28, by the user: all features that are implemented are allowed by default, but
  with a warning. The first one includes instructions on how to turn the warning off.
* 2026-12-29, by the user: the levels are named Proto, ARG, Ada2Y and Ada22, rather than
  Proto, ARG, WG9 and Std, so that it is clear which standard is meant.
* 2026-12-29, by the user: "Revision-202Y" (in the index "Revision of Ada 2022") is equivalent to "WG9 Approved", so
  Ada2Y.
* Open: is one level enough, or should single AIs be allowed by name as well?

## 9. As implemented (2026-12-29)

* `PSC.Ada_Issues` has the table and `Log_Use`. A line has the number, the status and a phrase for the messages, such as
  "a prefixed call for an untagged type"; the title is a comment. `build/make_ada_issues.py` reads the
  [index of the ARG](http://www.ada-auth.org/AI22-SUMMARY.HTML), which gives the same status as the first `!status` line
  (compared for six AIs), and updates the status and title of the AIs in the table. It stops at a value that it does not know.
* A use goes through `PSC.Messages` with the kind `Use_Of_AI`, so it is saved or dropped as other messages are during a
  trial or a directory search. Only when it would be written is it decided whether it is the first one, a warning or an error.
* The flags are those of section 5, and `-ai-status AI=LEVEL`, which overrides the table. It is there for the tests, as the
  table changes, and for a user who knows better. `a2xc.csh` has `-r LEVEL` (require) and `-q LEVEL` (allow). The compiler
  program has to be built again (`-b2`) before it knows them.
* Tests: `testsuite/Ada2Y/issue_status`. None of the 1707 executable tests of the ACATS that pass, which are all correct in
  Ada 2022, gets a warning.

### Features beyond Ada 2022 that work already

Found by trying a small program for each AI that allows something new. All have the status Ada2Y, so they give a warning by
default. GNAT 16.2 rejects the programs, or in the case of AI22-0059-1 does not know the aspect.

| AI | Feature | Reported |
|---|---|---|
| AI22-0036-1 | `T'Last` and so on in the `Default_Value` of T | in the parser. An enumeration literal there is not reported: the AI permits it formally, but it is common in existing programs |
| AI22-0059-1 | `Parallel_Calls` for types: accepted, without the rules for the primitive operations | in the parser |
| AI22-0091-1 | prefixed calls for untagged types | in the semantic phase |
| AI22-0134-1 | `Add_Named` and `Add_Unnamed` together | in the parser |
| AI22-0136-1 | indexing aspects for untagged types | in the semantic phase |
| AI22-0083-1 | conversions and renamings of dynamically tagged calls | no: the rule that it relaxes, 3.9.2 (9), is not checked at all, so the use is not recognized |
| AI22-0142-1 | access to an array component whose bounds depend on a discriminant | no: static matching is not checked there |

### Adding a feature

1. Add a line to the table in `psc-ada_issues.adb`, with the phrase for the messages, and run the script.
2. Call `Ada_Issues.Log_Use ("AI22-....-.", Pos)` in `ada_strict.y` for syntax, or in the semantic phase where it is
   certain that the feature is used. In a trial or a generic unit nothing special is needed.
3. Add a use to the tests of the feature, with `-ai-status` so that its output does not depend on the table.
