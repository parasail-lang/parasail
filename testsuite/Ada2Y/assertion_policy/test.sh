#  The default for pragma Assertion_Policy (RM 11.4.2)
for flags in "" "-assertions check" "-assertions ignore" "-assertions maybe"; do
  echo "*** $flags"
  a2xi policy.adb $flags -run
  echo "Exit status $?"
done
