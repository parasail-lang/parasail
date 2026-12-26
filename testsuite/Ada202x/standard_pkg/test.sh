RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

#  The types and operations of package Standard, in strict Ada

echo "*** Test 1: Types, subtypes, arrays, slices and strings"
$RUN types.adb -run

echo "*** Test 2: Literals, derived types, hiding and null arrays"
$RUN literals.adb -run

echo "*** Test 3: Things that must be rejected"
$RUN errors.adb -all-errors -run
echo "Exit status $?"

echo "*** Test 4: Standard hides declarations made visible by a use clause"
$RUN hides_use.adb -run
