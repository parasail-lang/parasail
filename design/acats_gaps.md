# Gaps in the ACATS noticed while working on strict Ada

Written 2026-12-29. Each entry is a rule that a bug or a test of ours concerned,
and for which no test was found in ACATS 4.2 or ACATS_2Y. Paragraph numbers are
those of the AARM draft of April 2026 (`AARM-2y-2026-04`).

This is not a survey of coverage. It was found by searching the sources, without
comments, for the constructs, and by reading the nearest tests, so a test that
is written in an unusual way can have been overlooked. Check again before
writing a test. Our own tests named here print the same as with GNAT.

## Rules that seem not to be tested

### 1. Initialization that is abandoned: 7.6.1(4)

An object is finalized only "if the object was successfully initialized".

* Nearest: C761006 has a component whose `Initialize` raises an exception, after
  another component was initialized. It checks that the exception is propagated
  and that the first `Initialize` was called, but not that the first component
  is finalized. C760010 checks only which exception is propagated.
* Missing: when the initialization of a composite object raises an exception,
  the parts that are done are finalized, once each, and neither the part that
  failed nor the object itself is. The exception can come from `Initialize`, the
  default expression of a component, an expression in an aggregate, or a function
  call; the object can be a record, an array, an extension or the return object
  of a function. The same if the task is aborted between two components.
* For an allocator, 20.1/3 only says that the parts may be finalized with the
  master that encloses the allocator, so a test must allow for that.
* Ours: `testsuite/Ada2Y/partial_initialization`. The interpreter did not finalize
  these parts. When that was fixed, C760010 passed too, but what it tests is the
  exception; it would also pass if the parts were not finalized.

### 2. Renaming of predefined operators: 8.5.4(7)

* Nearest: C83031A, C85017A, C854001, C854003 and the C87B tests rename only `"+"`, `"-"`,
  `"*"`, `"/"` and `"="`. B85013C and B85013D rename `"&"`, but are B-tests. The
  renamings of `"<"` and `">"` are of those in `Ada.Calendar`, and the one of
  `"**"` is of a function of a numerics package. A predefined operator that is
  implicitly declared in another package, `P."+"`, is renamed only in CXE4002,
  for a distributed program, apart from `"="`.
* Missing: a renaming-as-declaration of each kind of predefined operator
  (relational, logical, `"not"`, `"&"`, `"**"`, `"abs"`, `"mod"`, `"rem"`),
  by its own name and by another, and by the expanded name `P."<"` where the
  operator is only implicitly declared in `P`, also for a type derived from one
  with user-defined operators. The call must execute the predefined operator,
  not the renaming itself.
* Ours: `testsuite/Ada2Y/operator_renaming`. A renaming of `P."<"` as `"<"`
  called itself for ever here.

### 3. Dispatching to an operation of a local type: 3.9.2(20/3, 20.1/3)

* Nearest: C391003 and C760015 check that an overriding operation declared in a
  subprogram can use its variables, but with one execution of the subprogram at
  a time. C480001 and C650B04 have recursion and local extensions, for the
  accessibility rules.
* Missing: a subprogram with a local type extension is executed recursively, or
  by several tasks at once, and each dispatching call executes the operation
  with the variables of the execution that elaborated its type; in particular
  after an inner execution has returned.
* Ours: `testsuite/Ada2Y/local_types` (`recursion.adb`, `concurrent.adb`).

### 4. Finalization of a local collection: 7.6.1(11/6, 11.1/3)

* Nearest: C761002 has local access types, but the controlled type is declared in
  a library package. C760015 has a controlled type declared in a subprogram, but
  no allocators.
* Missing: both are local. The allocated objects are finalized when the
  subprogram is left, normally or by an exception, while the variables that
  `Finalize` uses still exist.
* Ours: `library_finalization/local_collections.adb`, `local_types/collections.adb`.

### 5. Extension of a type that is not completely defined: 13.14(7, 17)

* Nearest: B74103A has derived types, but they are not tagged. B74103D and
  B74103E have objects and instances. BDE0001 checks that an extension freezes
  the parent, but only with a primitive subprogram that comes too late.
* Missing: a record extension is an error before the full declaration of a
  private type, if that is the parent, or the type of a component of the parent:
  `type T is tagged private; type E is new T with null record;`.
* Ours: `testsuite/Ada2Y/freezing_errors/early.ads` (`N3`, `N4`).

### 6. Storage of two objects: 13.3(73.1/3 to 73.10/3)

* Nearest: only the foundations F458A00 and F552A00 use `Overlaps_Storage`, to
  compare containers. No test uses `Has_Same_Storage`.
* Missing: both attributes for the same object, for different objects, for an
  object and its component, for overlapping slices, for a parameter of a type
  passed by reference, and for objects without storage.
* Ours: `testsuite/Ada2Y/storage_attributes`, without overlapping parts.

## Tested, but thinly

* **Case expressions with composite values, 4.5.7(21/3).** All C457 tests have
  scalar values. C433008 has arrays, for another objective, and C434001 of
  ACATS_2Y has records. None was found with a controlled value, or with a
  function call as the dependent expression whose result needs finalization
  (also 7.6.1(13.1/6)). Case expressions as the initial value of an object had
  a bug here that no test showed.

## Tests that may be wrong

* **BA21A01, line 334, 10.2.1(9/3).** `ControlAggregate` is an instance of a package
  with `CT : FA21A00.My_Controlled := (Ada.Finalization.Controlled with 5);`, and is
  marked as an error. But `Ada.Finalization.Controlled` has preelaborable
  initialization, 7.6(5), and the rule is about the ancestor subtype of the
  aggregate, not about `My_Controlled`, whose `Initialize` is not called. GNAT 16.2
  reports the error as well, because of `My_Controlled`.

## Looked at, and tested well enough

* Private types seen from outside, 7.3(15/3): B74202\*, B74203\*, B730013.
* Other premature uses of private types and deferred constants, 13.14(17) and
  7.4(9/2): B74103\*, B74304\*, BDE0003; and what is allowed, CDE0001 to CDE0003.
* `Adjust` that fails in an initialization, 7.6.1(16/5): C761006.
* Operators as actual parameters of instances, 12.6: CC3601A, C67002C.
