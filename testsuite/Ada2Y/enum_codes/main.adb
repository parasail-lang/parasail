--  Enumeration representation clauses, Enum_Rep and Enum_Val (RM 13.4), and
--  the literals of a derived type, selected from a package
with Ada.Text_IO; use Ada.Text_IO;
procedure Main is
   package P is
      type Level is (Low, Middle, High);
      type Hidden is private;
      function Code (X : Hidden) return Integer;
      First : constant Hidden;
   private
      for Level use (Low => 1, High => 9, Middle => 5);
      type Hidden is new Level;
      function Code (X : Hidden) return Integer is (Hidden'Enum_Rep (X));
      First : constant Hidden := High;
   end P;

   package Q is
      type Grade is new P.Level;
      type Letter is ('a', 'b', Other);
      for Letter use (97, 98, 2 ** 40);
   end Q;

   type Int is range 0 .. P.Level'Enum_Rep (P.High);
   G : Q.Grade := Q.Middle;
   N : Integer := 7;
begin
   for L in P.Level loop
      Put (P.Level'Enum_Rep (L)'Image);
   end loop;
   New_Line;
   Put_Line (P.Code (P.First)'Image & Int'Last'Image);
   Put_Line (Q.Grade'Enum_Rep (G)'Image & Q.Grade'Enum_Rep (Q.High)'Image
             & Q.Grade'Pos (Q.Low)'Image);
   Put_Line (Q.Letter'Enum_Rep (Q.Other)'Image
             & Q.Letter'Enum_Val (98)'Image);
   Put_Line (Boolean'Image (Q."=" (G, Q.Middle)));
   Put_Line (Character'Enum_Val (65)'Image & Boolean'Enum_Rep (True)'Image);
   Put_Line (P.Level'Enum_Val (N)'Image);
exception
   when Constraint_Error => Put_Line ("Constraint_Error");
end Main;
