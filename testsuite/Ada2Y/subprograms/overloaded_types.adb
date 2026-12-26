--  Types with the same name in overloaded procedures
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Exceptions; use Ada.Exceptions;
procedure Overloaded_Types is
   procedure P (X : Integer);
   procedure P (X : String);
   procedure P (X : Integer) is
      type R is record A, B : Integer; end record;
      type E is (Red, Green);
      Oops : exception;
      V, W : R := (X, X + 1);
   begin
      W.B := 5;
      Put_Line (Boolean'Image (V = W) & E'Image (E'Last));
      raise Oops with "one";
   exception
      when O : others => Put_Line (Exception_Name (O) & " " & Exception_Message (O));
   end P;
   procedure P (X : String) is
      type R is record S : String (1 .. 3); C : Character; end record;
      type E is (Blue, Black, White);
      V : R := (X, 'c');
      W : R := (X, 'c');
   begin
      Put_Line (Boolean'Image (V = W) & E'Image (E'Last) & V.C);
      W.S (2) := 'x';
      Put_Line (Boolean'Image (V = W) & " " & W.S);
   end P;
begin
   P (3); P ("abc"); P (4);
end Overloaded_Types;
