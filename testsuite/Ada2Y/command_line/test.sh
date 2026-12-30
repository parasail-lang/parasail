#  Ada.Command_Line.  The flags of a2xi come before -run or -command, and what
#  follows belongs to the program.
run() {
  echo "*** $*"
  a2xi "$@"
  echo "Exit status $?"
}
run show_arguments.adb -run
run show_arguments.adb -run fail
run -I . show_arguments.adb -run -I "two words" "" -command
run show_arguments.adb -run x raise
run show_arguments.adb -command Show_Arguments first -run
run show_arguments.adb -command
run show_arguments.adb -command first
run no_main.adb -run first
run no_main.adb -command no_main
