with Ada.Text_IO; use Ada.Text_IO;
with Counters; use Counters;
--  Values that are used after the function that made them has returned, and
--  after other calls have used the same part of the stack
procedure Kept is

   generic
      Step : Integer;
   package Makers is
      function Make return Counters.Change;
      function Make_Reader return Reader is (Total.Value'Access);
   end Makers;

   package body Makers is
      function Make return Counters.Change is
         Local : constant Integer := Step;
      begin
         Total.Add (Local);
         return Total.Add'Access;
      end Make;
   end Makers;

   package By_Two is new Makers (2);

   function Use_Stack (N : Natural) return Integer is
      A : array (1 .. 20) of Integer := (others => N);
   begin
      if N > 0 then
         A (N mod 20 + 1) := Use_Stack (N - 1);
      end if;
      return A (1) + A (20);
   end Use_Stack;

   First  : constant Counters.Change := Adder;
   Second : constant Counters.Change := By_Two.Make;
   R      : constant Reader := By_Two.Make_Reader;
begin
   if Use_Stack (30) < 0 then
      Put_Line ("negative");
   end if;
   First (10);
   Second.all;
   Put_Line (R.all'Image);
   First.all;
   Put_Line (Total.Value'Image);
end Kept;
