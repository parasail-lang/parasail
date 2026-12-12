RUN="a2xi ../aaa.a2i"

#  Units named in "with" clauses but not on the command line are found
#  by searching the directory of the main file (Greet, in greet.a2i and
#  greet.a2x) and the directories given by -I (Greet.Child).
#  unused.a2x has a syntax error, but is not needed, so it is ignored.

echo "*** Test 1: Units in the same directory and in a -I directory"
$RUN main.a2x -I inc -command Main

echo "*** Test 2: A child unit brings in its parent"
$RUN child_only.a2x -I inc -command Child_Only

echo "*** Test 3: A unit used without a with clause is not visible"
$RUN nowith.a2x -command No_With

echo "*** Test 4: A unit named in a with clause that is not found"
$RUN main.a2x -command Main

echo "*** Test 5: A syntax error in the file meant to define a needed unit"
$RUN main.a2x -I badinc -command Main
