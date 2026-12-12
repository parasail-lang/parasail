RUN="psli ../aaa.psi"

#  Units not named on the command line are found by searching the
#  directory of main.psl (Helper, in helper.psi and helper.psl) and the
#  directories given by -I (Other).  broken.psl has a syntax error,
#  but none of its units is needed, so it is ignored.

echo "*** Test 1: Units in the same directory and in a -I directory"
$RUN main.psl -I inc -command main

echo "*** Test 2: -Idir form; the first directory with the unit wins"
$RUN main.psl -Iinc2 -I inc -command main

echo "*** Test 3: A needed unit defined twice in one directory"
$RUN main.psl -I dup -command main

echo "*** Test 4: A syntax error in the file meant to define a needed unit"
$RUN main.psl -I bad -command main

echo "*** Test 5: A -I directory that does not exist"
$RUN main.psl -I no_such_dir -command main

echo "*** Test 6: Without -I, Other is not found"
$RUN main.psl -command main
