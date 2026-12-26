# Plan: one copy of each type descriptor in an executable

## 1. The problem

Every LLVM file contains the descriptor of each type that it uses, as a stream
of bytes with `internal` linkage, so the linker keeps all of them.
`Reconstruct_Type_Descriptors` (`interpreter/psc-interpreter.adb`) then reads
every copy when the program starts, and keeps the first one of each name.

Measured with `word_count.adb` and everything that is linked with it (168
files):

| | In the executable | One copy each |
|---|---|---|
| Type descriptor streams | 4,840 | 1,948 |
| their size | 2,016,234 bytes | 761,189 bytes |
| String streams | 16,121 | 4,873 |
| their size | 657,013 bytes | 297,417 bytes |

`Univ_Integer` alone is there 67 times.  Within the 165 files of the Ada
library the ratio is 5.3: 1,437,476 bytes against 271,924.

The linker cannot merge the copies as they are.  416 names occur in more than
one file, and only one of them has the same bytes everywhere.  But the copies
seem to agree in substance: for every one of the 416 names they have the *same
length*, and only 10% of the byte positions vary.  Two kinds of numbers have a
meaning only in one file or one run of the compiler, and explain this:

- the index of a string in the table of the file (`Local_String_Index`)
- the index of a type in the run of the compiler (`Type_Index`), by which
  descriptors refer to one another

## 2. Which linkage

`common` does not fit the descriptors themselves.  LLVM accepts it only for
variables that are initialized with zeros (`'common' global must have a zero
initializer!`).  What does the same for constants is `linkonce_odr`: the linker
keeps one of all definitions with the same name.  Tested with LLVM 22 on macOS:

- two files defining the same `linkonce_odr constant` give one copy and one
  address, also after `ld -r`, which we use for `ada_rts.o`
- for ELF, add `comdat any`; `llc` then puts the constant in a section group of
  its own, which the linker can drop as a whole.  Without it only the *symbol*
  is shared, and the bytes stay.  (Tested with `ld.lld`; not yet run on Linux.)

`common` does fit the variable that holds the address of the descriptor at run
time.  See step 3.

ODR ("one definition rule") is a promise that all definitions are equivalent.
Section 4 is about keeping it.

## 3. Steps

### Step 1: streams that mean the same in every file (done)

Each descriptor and each string is now an object of its own (see
`Streamed_Object_Table` in `interpreter/psc-interpreter.ads`):

    @"$str.<digest>" = { cell, stream }
    @"T$Desc"        = { cell, N, addresses of N strings, stream }

The strings are those that the stream of the descriptor uses, numbered by first
use, so an index in the stream does not depend on the file.  One descriptor
refers to another by its *name* instead of its `Type_Index`; the plan had a
second table with pointers to the other descriptors, but a name is a string
like any other, and types are looked up by name at run time anyway.  `Index`,
`Location` and the list of unfinished types, which have a meaning only within
one run, are cleared before the descriptor is written.

A string is named by the SHA-1 digest of its contents.  `Type_Desc_Link_Name`
gives different names to any two types (`Make_Link_Name` replaces several
characters by "$", and does not keep them apart).

The run-time procedures have new names, `_psc_init_strings` and
`_psc_init_type_descriptors`, so that linking an old object file fails instead
of producing a program that crashes.  **After getting this version, compile
the libraries and the compiler again**, with the interpreter, since a compiler
program of an older version writes the old format:

    make build_ada202x DEBUG=off
    bin/a2xc.csh -i -O2 -b3

This took 7 minutes on a machine with 8 processors, starting from a copy of the
sources without object files.  With an interpreter built for debugging it takes
much longer.

Result: 9,042 copies of 2,939 descriptors and 25,092 copies of 7,426 strings in
the files of the libraries and the compiler, and all copies of each are the
same, byte for byte.  `testsuite/Ada2Y/descriptors.py` checks this.  (That took
some corrections, see step 2.)

### Step 2: linkage (done)

The objects for descriptors and strings are `linkonce_odr`, so the linker
keeps one of each.  With ELF they need a `comdat` as well, which the compiler
adds for the flag `--comdat`; `a2xc.csh` and `pslc.csh` pass it if the system is
not macOS.  Linking two ELF files with `ld.lld` confirmed that it is necessary
(without it, only the symbols are merged) and that it works after `ld -r` too.

What came up:

- **The type name is not enough as the name of the object.**  When the ParaSail
  library is compiled as a part of the Ada library, 14 of the 118 types that a
  small ParaSail program shares with it have another descriptor than in the
  program, since some names are written with "." instead of "::".  Merging
  these made type descriptors refer to types that did not exist.  So the name
  of the object includes a digest of its contents: `@"T$Desc.<digest>"`.  Only
  equal objects are merged, whatever the reason for a difference is, and
  if there are two, the first one is used, as before.  This also covers the risk
  of linking files that were compiled with different versions of a library.
- **Three more fields depended on the run of the compiler**: the "address" of a
  type parameter (really a type index), `Type_Kind` (set when the first array
  of a type is created) and `Controlled_Parts` (computed when first needed).
  They made 92 types of ParaSail and 2 of Ada differ, until
  `Without_Indices` and `Param_Array_Ptr_Write` left them out.  The first
  version of `descriptors.py` missed this, since it compared only a part of
  each object.
- **Exported weak symbols are expensive on macOS.**  The dynamic loader looks at
  each of them when the program starts, which took 14 ms more.  So compiled Ada
  programs are linked with `-no_exported_symbols` there.
- **Constants** of large types remain as they were: their streams use the string
  table of the file.  How many occur in several files has not been measured.

| `word_count.exe` | before | after |
|---|---|---|
| descriptors | 4,840 | 1,948 |
| strings | 16,121 | 4,873 |
| size | 17,796,912 | 14,801,504 |
| size, without symbols | 12,421,072 | 9,563,632 |
| time to start | 42 ms | 40 ms |

### Step 3: one cell for each descriptor (done)

Before, each file had a table `@$Types`, and code that needed a descriptor
loaded the address of the table, then the entry.  Now there is one variable
for each type name in an executable:

    @"T$Cell" = common global i64* null

Code loads the cell of the type directly: one load instead of two.  Here
`common` linkage fits, since the initial value is null; it needs no `comdat`.

Each file has a list of the objects and cells of the types that it uses, and
passes it to `_psc_init_type_desc_cells`.  This skips a type whose cell is not
null, and creates the others.  So a descriptor is read once, where before it was
read by every file that uses the type.  The three passes stay, since
types refer to one another, and work on the types that are new in this file.

The descriptors that a type needs are in the list of the same file, so no file
depends on another one having been initialized first.  The cells are filled
before the main program starts, by one thread.

| `word_count.exe` | before step 1 | step 2 | step 3 |
|---|---|---|---|
| descriptors read when it starts | 4,840 | 4,840 | 1,948 |
| time to start (median) | 45 ms | 42 ms | 38 ms |
| size | 17,796,912 | 14,801,504 | 15,079,424 |
| size, without symbols | 12,421,072 | 9,563,632 | 9,629,696 |

The program grows a little again because of the names of the cells.

The code that renumbered types when the tables of all operations of a file
were combined (`Type_Index_Usage`) is gone.  Strings still have a table for each
file (`@$Strings`), and could have cells in the same way.

### Step 4: one copy of the code of an instance

The code of an instance is now in the file with the instantiation
(`Decl_Compile_Pos`).  With descriptors shared, operations of structurally
equal instances can be shared too: `linkonce_odr` functions, named by the full
type name.  This goes together with the "structural instantiations" that are
planned for generics (`design/ada_generic_sharing_plan.md`).

### Step 5: no reconstruction at all (later)

Lay out the descriptor as an LLVM constant of the type that the run-time uses,
with real pointers, so that nothing is read when a program starts.  Starting a
program takes 0.04 s at present, so this is not urgent.  It ties the compiler
to the layout of `Type_Descriptor` (`lib/type_desc_llvm_utils.psl` has a
start); strings, which are unique by table lookup at run time, and storage
regions are the difficult parts.

## 4. Risks

- **Two different descriptors with the same name.**  This did happen; the digest
  in the name of the object solves it (see step 2).
- **Spelling.**  Names in strict Ada must be folded (`-fold-case`, done).
- **Order.**  If the front end finds the operations or nested types of a type
  in a different order in two files, the streams differ.  The equal lengths
  suggest that this does not happen, but do not prove it; the check of step 1
  will show it.
- **Limits.**  `Stream_Rep_Type` allows 2**16 bytes, and a local string index
  has 16 bits.  Tables for each descriptor make the second one harmless.
- **Libraries as archives.**  From a `.a` file the linker takes only members
  that are referenced.  Operations found by name at run time would be missing,
  so the libraries remain single object files made with `ld -r`.
- **ParaSail and Sparkel** use the same compiler; `pslc.csh` must keep working.

## 5. State

Steps 1 to 3 are done, with macOS and LLVM 22.  After each, these gave the same
results as before: `testsuite/Ada2Y/compiled.py`, the regression suites of all five
languages, and 17 of the tests in `testsuite/ParaSail` with compiled code.
`testsuite/Ada2Y/descriptors.py` checks that all files agree on each type.

Not done or not tested:

- running compiled programs on Linux (only linking ELF files was tested)
- `pslc.csh -b1` to `-b3`, the ParaSail compiler compiled by itself
- step 4 and step 5
- cells for strings, and shared constants
