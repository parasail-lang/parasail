# Examples of standard Ada

These programs are written in standard Ada (`.ads` and `.adb`), and run
unchanged with the Ada202x interpreter and with GNAT:

    a2xi n_queens.adb -run

The other units that a program needs, such as `rationals.ads` for
`linear_equations.adb`, are found by file name.

| Program | Shows |
|---------|-------|
| `bottles_on_wall`, `word_count`, `n_queens` | loops, strings, arrays, text input and output |
| `calculator` | a recursive-descent parser, exceptions |
| `game_of_life` | modular types, two-dimensional arrays |
| `stable_marriage`, `topological_sort` | algorithms, `Ada.Containers` |
| `linear_equations` with `rationals`, `gauss_jordan` | a private type with operators, a generic with a formal field |
| `expression_tree` with `expressions` | tagged types and dispatching |
| `tree_sort` with `sorted_trees` | a generic container that frees its storage with `Ada.Finalization` |
| `parallel_qsort`, `map_reduce` | generics that divide work among tasks |
| `dining_philosophers`, `prime_sieve`, `pipeline` with `bounded_buffers` | tasks, rendezvous, protected objects |

Several have a counterpart in ParaSail in `../examples`.

## Errors

The programs in `errors/` have deliberate mistakes, to show how the
interpreter reports them:

| Program | Mistakes |
|---------|----------|
| `missing_punctuation` | missing `;`, `)`, `is`, `then`; `=` for `:=`; `;` for `is` |
| `lost_ends` | a missing `end loop` and a missing `begin`, located by the indentation |
| `misspelled_words` | misspelled reserved words; `==`, `!=`, `+=`, `else if` |
| `unknown_names` | misspelled names, a missing `use` clause |

After a syntax error the program is repaired as the message says, if the
interpreter is confident about it, and then checked as usual, but not executed.
