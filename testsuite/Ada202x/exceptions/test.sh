RUN="a2xi ../aaa.a2i -I ../../ACATS/support"

echo "*** Test 1: Raising and handling exceptions"
$RUN handlers.adb -run
echo "Exit status $?"

echo "*** Test 2: Failures found by the interpreter raise Constraint_Error"
$RUN predefined.adb -run
echo "Exit status $?"

echo "*** Test 3: An exception that is not handled"
$RUN unhandled.adb -run
echo "Exit status $?"
$RUN unhandled_check.adb -run
echo "Exit status $?"
