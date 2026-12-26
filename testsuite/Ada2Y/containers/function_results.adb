--  Iterating over a container returned by a function calls it only once

with Ada.Containers.Vectors; with Ada.Text_IO; use Ada.Text_IO;
procedure U7 is
   package V is new Ada.Containers.Vectors (Positive, Integer);
   Calls : Natural := 0;
   package P is
      type Rec is tagged record L : V.Vector; end record;
      function Items (R : Rec) return V.Vector;
      function Some_Of (R : Rec; N : Positive) return V.Vector;
   end P;
   package body P is
      function Items (R : Rec) return V.Vector is
      begin Calls := Calls + 1; return R.L; end Items;
      function Some_Of (R : Rec; N : Positive) return V.Vector is
         Res : V.Vector;
      begin
         for I in 1 .. N loop Res.Append (R.L (I)); end loop;
         Calls := Calls + 1; return Res;
      end Some_Of;
   end P;
   R : P.Rec;
   function Get return V.Vector is begin Calls := Calls + 1; return R.L; end Get;
begin
   for I in 1 .. 4 loop R.L.Append (I * I); end loop;
   for X of Get loop Put (X'Image); end loop; New_Line;
   for X of R.Items loop Put (X'Image); end loop; New_Line;
   for X of R.Some_Of (2) loop Put (X'Image); end loop; New_Line;
   for X of reverse P.Items (R) loop Put (X'Image); end loop; New_Line;
   for X of R.L loop X := X + 1; end loop;
   for X of R.L loop Put (X'Image); end loop; New_Line;
   Put_Line (Calls'Image);
end U7;
