--  A parallel loop with a procedural iterator
with Ada.Text_IO; use Ada.Text_IO;
procedure Parallel_Loop is

   subtype Index is Integer range 1 .. 20;
   type Flags is array (Index) of Integer;

   procedure Each_Index (Process : not null access procedure (I : Index))
     with Parallel_Iterator, Nonblocking;

   procedure Each_Index (Process : not null access procedure (I : Index)) is
   begin
      parallel for I in Index loop
         Process (I);
      end loop;
   end Each_Index;

   Squares : Flags := (others => 0);
   Sum     : Integer := 0;
begin
   parallel for (I) of Each_Index loop
      Squares (I) := I * I;
   end loop;
   for S of Squares loop
      Sum := Sum + S;
   end loop;
   Put_Line (Integer'Image (Sum));
end Parallel_Loop;
