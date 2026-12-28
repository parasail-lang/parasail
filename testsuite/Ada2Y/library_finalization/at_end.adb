--  Library-level objects are finalized after the main program, in the opposite
--  order of their elaboration.
with Ada.Text_IO; use Ada.Text_IO;
with Heap_Objs;
with More;
with Objs;
procedure At_End is
   Local : Objs.Obj;
begin
   Local.Id := 9;
   More.Last.Id := 7;
   Heap_Objs.P := new Objs.Obj;
   Heap_Objs.P.Id := 8;
   Objs.First.Id := 10;
   Put_Line ("main done");
end At_End;
