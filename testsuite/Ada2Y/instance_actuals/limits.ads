package Limits is
   type Level is range 0 .. 100;
   Low : constant Level := 5;
   High : constant Level := Low * 2;
   type Color is (Red, Green, Blue);
   Best : constant Color := Green;
   Ratio : constant Float := 2.5;
end Limits;
