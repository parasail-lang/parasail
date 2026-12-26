--  Default values of components are evaluated for each component

with Ada.Text_IO; use Ada.Text_IO;
procedure Default_Values is
   N : Integer := 0;
   function Next return Integer is begin N := N + 1; return N; end Next;
   type R is record X : Integer := Next; end record;
   type A is array (1 .. 2) of R;
   type AA is array (1 .. 3) of A;
   type AAA is array (1 .. 2) of AA;
   V : AA; W : AAA;
   type I is range 0 .. 10 with Default_Value => 5;
   subtype S is I range 6 .. 10;
begin
   Put_Line (V (3) (2).X'Image & W (2) (3) (2).X'Image);
   declare
      X : S;
   begin
      Put_Line (X'Image);
   end;
exception
   when Constraint_Error => Put_Line ("CE");
end Default_Values;
