--  Loops whose body is called by an iterating procedure
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Ordered_Maps;
procedure Basics is

   procedure Count
     (From, To : Integer; Process : not null access procedure (N : Integer))
   is
   begin
      for I in From .. To loop
         Process (I);
      end loop;
   end Count;

   procedure Pairs
     (Process : access procedure (Left : Integer; Right : in out Integer);
      Times   : Positive := 2)
   is
      Value : Integer := 10;
   begin
      for I in 1 .. Times loop
         Process (I, Value);
      end loop;
      Put_Line ("Value is" & Integer'Image (Value));
   end Pairs;

   package Maps is new Ada.Containers.Ordered_Maps (Integer, Integer);
   Squares : Maps.Map;
   Sum     : Integer := 0;
begin
   --  The body takes the place of the last parameter
   for (N) of Count (1, 4) loop
      Sum := Sum + N;
   end loop;
   Put_Line ("Sum is" & Integer'Image (Sum));

   --  With the types of the parameters, and nested
   for (I : Integer) of Count (1, 3) loop
      for (J : Integer) of Count (From => I, To => 3) loop
         Put (Integer'Image (I * J));
      end loop;
      New_Line;
   end loop;

   --  The place of the body is given by a box
   for (L, R) of Pairs (Process => <>, Times => 3) loop
      R := R + L;
   end loop;
   for (L, R) of Pairs (<>) loop
      R := R * L;
   end loop;

   --  With an iterator filter
   for (N) of Count (1, 10) when N mod 3 = 0 loop
      Put (Integer'Image (N));
   end loop;
   New_Line;

   --  With declarations in the body
   for (N) of Count (1, 3) loop
      declare
         Square : constant Integer := N * N;
         procedure Add is
         begin
            Squares.Insert (N, Square);
         end Add;
      begin
         Add;
      end;
   end loop;

   --  Of a container
   for (C) of Squares.Iterate loop
      Put (Integer'Image (Maps.Key (C)) & " ->"
           & Integer'Image (Maps.Element (C)) & ";");
   end loop;
   New_Line;
end Basics;
