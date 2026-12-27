--  Calls through values that designate subprograms, from inner subprograms
with Ada.Text_IO; use Ada.Text_IO;
with Steps;
procedure Call_Through is
   Count : Integer := 0;

   procedure Bump is
   begin
      Count := Count + 1;
   end Bump;

   type Action is access procedure;

   Named     : constant Action := Bump'Access;
   Anonymous : access procedure := Bump'Access;

   procedure Through_Named is
   begin
      Named.all;
   end Through_Named;

   procedure Through_Anonymous is
   begin
      Anonymous.all;
   end Through_Anonymous;

   procedure With_Bump    is new Steps.Finally (Bump'Access);
   procedure With_Nothing is new Steps.Finally (null);
begin
   Through_Named;
   Through_Anonymous;
   With_Bump;
   With_Nothing;
   Put_Line (Count'Image);

   Steps.Each (Steps.Add'Access);   --  uses a variable of its package
   Put_Line (Steps.Sum'Image);
end Call_Through;
