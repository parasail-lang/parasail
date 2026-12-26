# Better error recovery for strict Ada

This is about `.ads` and `.adb` files, handled by `ada_parser/`. The dialects
with significant indentation (`.a2i`, `.psl` and so on) are not changed.
What was learned along the way is in `ada_error_recovery_notes.md`.

## Before

The first unexpected token gave `Syntax Error`, with no hint. The parser then
threw away everything up to the next `;`, using the `error ';'` rules in
`ada_strict.y`. A missing `is` or `begin` therefore gave a cascade of errors,
and nothing after a syntax error was ever analyzed.

An undeclared name gave `X is not defined`, again with no hint.

## The idea

ayacc's parser runs semantic actions as it goes, so it cannot back up. But its
tables are in packages of their own (`Ada_Strict_Shift_Reduce` and
`Ada_Strict_Goto`), and can be used without the actions. So:

1. The lexer reads the **whole file** into a list of tokens, each with its
   position, and whether it is the first on its line.
2. A **recognizer** runs the parsing tables over the list, keeping only states.
   Its stack is a linked structure that is never overwritten, so the state
   before every token is still there, at the cost of one integer per token.
   Going back, and trying something, are both cheap.
3. At an error it makes a list of **possible repairs**, tries each one, sees how
   far the recognizer then gets, and takes the cheapest. The repair is made in
   the list of tokens, and is reported.
4. The **real parser** reads the repaired list, and never sees an error.

The new package is `Ada_Strict_Recovery`. The grammar stays as it is. A correct
file costs one extra pass with no actions.

This is the method of Burke and Fisher (1987), plus indentation and names.

## Repairs

| Kind | Examples |
|---|---|
| Insert a token | `;`, `is`, `then`, `loop`, `)`, `:=`, `=>` |
| Replace a token | `;` by `is`; `=` by `:=`; `:=` by `=`; `,` by `;` |
| Delete a token | `;;`, an extra `)`, `then;` |
| Join or split tokens | `: =`, `==`, `!=`, `&&`, `+=`, `else if`, `endif`, `elseif` |
| Insert a phrase | `begin`, `end if;`, `end loop;`, `end Name;`, `null;` |
| Delete a phrase | an extra `end if;` |
| Correct the spelling | `procedur`, `retrun`, `bigin` |
| Give up on an item | drop the declaration or statement, and go on after it |

Each repair has a cost: low for common slips, high for unlikely ones. The cost
goes up if the recognizer soon meets another error, and if the layout does not
agree. The last kind is used only if nothing else works.

## Indentation

Layout has no meaning in Ada, so it only chooses between repairs that are
equally possible. It never makes a correct program incorrect. The "indent" of a
construct is the column of the first token on the line where it starts.

* **`is` or `;`** after a subprogram specification: `is` if the next line is
  indented further, or is `begin`; otherwise `;`.
* **`;` instead of `is`**: found when there is a `begin` or an `end Name;` too
  many. Look back for the specification with the same name, or with the same
  indent as the `begin`.
* **Missing `end`**: goes before the first later line whose indent is not more
  than that of the construct, and not just before the error. The message
  names the construct and its line.
* **Wrong `end`**: in `end if;` where `end loop;` is expected, the `end` belongs
  to the construct with the same indent. So it is either a wrong word, or the
  `end` of something further out, with one missing before it.
* **An `end` that closed the wrong thing**: `end if;` can close an inner `if`
  that it is not lined up with. The error is then found much later. Such an
  `end` is remembered, and is the first suspect.
* **Missing `begin`**: before the first statement, unless there is a `begin`
  further on with the indent of the subprogram.
* **Where to resume** after giving up on an item: at the next line that is
  indented no further than the item.

Names matter as much. `end Name;` is compared with the open constructs, since a
grammar cannot do that.

## Messages

* Say what to do: `missing ";"`, `"=" should be ":="`.
* Point at the right place. Something missing is reported just after the
  previous token, not at the next one, which may be many lines further on.
* If there is no repair, say what was found and what was expected, in the words
  of the manual ("a statement", "an expression") when there are many choices.
* Report one error per mistake.
* Print each message once. It was printed on both the standard output and the
  standard error output.

## Spelling

* **Reserved words.** An identifier near a syntax error is compared with the
  reserved words that would be allowed there. The distance counts a letter
  added, dropped, changed or swapped with its neighbour. One such error is
  allowed in a short word, and two in a word of six letters or more. The word
  is changed only if the parse can then go on, so the identifier `Lop` is safe.
* **A reserved word used as a name** (`Range : Integer;`) is reported as such.
* **Identifiers.** When a lookup finds nothing, the names visible at that point
  are compared with the one given. The same goes for a component or an entity
  of a package after a dot, and for the units in the library after `with`.
  A suggestion only improves the message: the program is not changed.

## Analysis after a repair

If every syntax error was repaired with some confidence, semantic analysis goes
ahead, so that one run reports more. The program is never executed, and the
exit status is 1.

## Phases

1. This plan, and tests with typical mistakes (`testsuite/Ada2Y/syntax_*`).
2. The list of tokens, the recognizer, single-token repairs, messages.
3. Constructs: indentation, `end`, `is`, `begin`.
4. Spelling of reserved words, and habits from other languages.
5. Spelling of identifiers, and analysis after a repair.
6. `ada_examples` and more tests in `testsuite/Ada2Y`.

## Risks

* **B tests.** The ACATS grades by line. The list of B tests that pass is the
  check that messages have not moved to worse places.
* **Speed.** Recognizing is a table walk. Trials happen only at an error, and
  each looks ahead a bounded number of tokens.
* **Wrong guesses.** A wrong repair can be worse than none. Each must take the
  parse beyond the error, and the number of errors per file is limited.
* **Order.** Lexical errors are now reported before syntax errors.
