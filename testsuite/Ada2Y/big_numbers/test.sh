#  Correct programs: Ada.Numerics.Big_Numbers (A.5.5 to A.5.7).  GNAT 15 prints
#  a blank before numbers that are not negative, rounds down in To_String of a
#  Big_Real, and is wrong for "mod" with a negative right operand.
export LC_ALL=C   # for the order of the files
for unit in *.adb; do
  echo "*** $unit"
  a2xi $unit -run
  echo "Exit status $?"
done
