#  Correct programs: tasks and protected objects of library packages.  They
#  produce the same output with GNAT, except for the message about the exception
#  that ends "failed_activation".
for unit in failed_activation in_generics in_packages with_finalization \
  with_statements
do
  echo "*** $unit"
  { a2xi $unit.adb -run; echo "Exit status $?"; } 2>&1 |
    sed -e 's/^.*aaa\.a2i:[0-9:]*/aaa.a2i:/'
done
