# Nonreturning subprograms: `No_Return` (RM 6.5.1)

Status: done 2027-01-01, except for access-to-subprogram types. The objectives and tests are in `ACATS_2Y/Tests_RM_6_5_1`: C651050, B651050 and B651051. In Ada2Y:
`no_return` and `no_return_errors`. The rules are those of the AARM for Ada 202Y, with AI22-0090-1 and AI22-0093-1.

## 1. Design

* `semantics/psc-trees-semantics-nonreturning.adb` has all checks: the value is static; the results and return statements of a nonreturning subprogram; null procedures; overriding;
  renamings as bodies; formal subprograms; confirming aspects of instances.
* A nonreturning procedure raises `Program_Error` if its body completes. The statements are wrapped (`Raise_At_End` in `static.adb`), so that no handler of the body sees the exception,
  and it seems to come from the call. This also works for calls through a formal subprogram or an access value, which don't know that the procedure is nonreturning.
* The parser marks null procedures with the hidden aspect `Is@Null`, and keeps the aspects of an instance as `No_Return@Instance`. The obsolescent pragma becomes an aspect.
* A nonreturning formal subprogram gives a warning, as AI22-0090-1 has status Ada2Y.

## 2. Differences from GNAT

* With GNAT, a handler of the procedure itself can handle the `Program_Error` (reported in `GNAT_Issues_RM_6_5_1_No_Return.md`).
* GNAT does not have the rules of the two AIs yet.

## 3. Left

* `No_Return` of an access-to-subprogram type (AI22-0090-1) belongs to `rm_3_10_access_to_subprogram_plan.md`, which gives each such type an identity of its own. Today it has no effect,
  with a warning.
