--  A function whose result has a constraint, which is not allowed, and an
--  expression function without "is"
with Ada.Text_IO; use Ada.Text_IO;
procedure Result_Types is
   function Stars return String (1 .. 3) is
   begin
      return "***";
   end Stars;

   function Twice (X : Integer) return Integer (2 * X);

   function Half (X : Integer) return Integer range 0 .. 10 is
   begin
      return X / 2;
   end Half;
begin
   Put_Line (Stars & Twice (3)'Image & Half (3)'Image);
end Result_Types;
