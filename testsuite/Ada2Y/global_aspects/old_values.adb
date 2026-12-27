--  Preconditions, and postconditions with 'Old and 'Result
pragma Assertion_Policy (Check);
with Ada.Text_IO;    use Ada.Text_IO;
with Ada.Assertions; use Ada.Assertions;
procedure Old_Values is
   Level : Integer := 5;

   procedure Raise_By (N : Integer)
     with Pre => N > 0, Post => Level = Level'Old + N;

   procedure Raise_By (N : Integer) is
   begin
      Level := Level + (if N = 3 then 4 else N);   --  wrong for 3
   end Raise_By;

   function Next (X : Integer) return Integer
     with Post => Next'Result = X + 1;

   function Next (X : Integer) return Integer is
     (if X = 7 then X else X + 1);                 --  wrong for 7

   procedure Try (N : Integer) is
   begin
      Raise_By (N);
      Put_Line ("level" & Level'Image);
   exception
      when Assertion_Error =>
         Put_Line ("Assertion_Error for" & N'Image);
   end Try;
begin
   Try (2);
   Try (3);
   Try (-1);
   Put_Line (Integer'Image (Next (6)));
   Put_Line (Integer'Image (Next (7)));
exception
   when Assertion_Error =>
      Put_Line ("Assertion_Error for Next");
end Old_Values;
