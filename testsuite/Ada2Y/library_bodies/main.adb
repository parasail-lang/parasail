with Ada.Text_IO; use Ada.Text_IO;
with Twice, Say, Hello, Specced, Checked;  with Ada.Assertions;
procedure Main is
   type F is access function (X : Integer) return Integer;
   type P is access procedure (S : String);
   type H is access procedure;
   A : F := Twice'Access;
   B : P := Say'Access;
   C : H := Hello'Access;
   procedure Run (G : access function (X : Integer) return Integer) is
   begin
      Put_Line (G (21)'Image);
   end Run;
begin
   Put_Line (A (4)'Image);
   Put_Line (Twice (5)'Image);
   B ("say");
   Say;
   Say ("x");
   C.all;
   Hello;
   A := Specced'Access;
   Put_Line (A (4)'Image);
   Run (Twice'Access);
   Checked (7);
   begin
      Checked (10, 1);
   exception
      when Ada.Assertions.Assertion_Error => Put_Line ("precondition");
   end;
   begin
      Checked (Times => 5, N => 1);
   exception
      when Ada.Assertions.Assertion_Error => Put_Line ("postcondition");
   end;
end Main;
