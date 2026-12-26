RUN="a2xi ../aaa.a2i -I ../../ACATS/support -I units"

#  Files with the suffixes .ads and .adb are in strict Ada: layout and the
#  case of names do not matter, and a context clause applies also to the
#  body and the children of the unit.

echo "*** Test 1: -run without a name runs the procedure in the .adb file"
$RUN main.adb -run

echo "*** Test 2: The case of the name does not matter"
$RUN main.adb -command mAIN

echo "*** Test 3: A child named before its parent"
a2xi ../aaa.a2i -I ../../ACATS/support units/shapes-more.ads \
  units/shapes-more.adb units/shapes.ads units/shapes.adb main.adb -run

echo "*** Test 4: No procedure to run"
$RUN units/shapes.adb -run
echo "Exit status $?"
$RUN -run
echo "Exit status $?"

echo "*** Test 5: Syntax errors, and something not yet supported"
$RUN errors.adb -run
echo "Exit status $?"
