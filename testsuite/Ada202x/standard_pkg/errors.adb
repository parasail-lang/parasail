--  Names in A2X.Core are not directly visible in strict Ada, and there is
--  no implicit conversion between Integer and Float.

with Report; use Report;
procedure Errors is
   S : Univ_String := "abc";
   F : Float := 1.0;
   I : Integer := 2;
begin
   Println ("abc");
   F := I;
   I := "abc";
end Errors;
