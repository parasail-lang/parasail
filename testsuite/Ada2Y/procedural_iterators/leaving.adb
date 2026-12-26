--  Statements that leave a loop with a procedural iterator
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
procedure Leaving is

   type Noisy is new Ada.Finalization.Limited_Controlled with null record;
   overriding procedure Finalize (Object : in out Noisy) is
   begin
      Put_Line ("  finalized");
   end Finalize;

   procedure Count (To : Integer; Process : access procedure (N : Integer))
     with Allows_Exit;

   procedure Count (To : Integer; Process : access procedure (N : Integer)) is
      Object : Noisy;
   begin
      for I in 1 .. To loop
         Process (I);
      end loop;
      Put_Line ("  not left");
   exception
      when others =>   --  Leaving the loop is not an exception
         Put_Line ("  exception in Count");
         raise;
   end Count;

   function First_Multiple (Of_Value, Limit : Integer) return Integer is
   begin
      for (N) of Count (Limit) loop
         if N > 1 and then N mod Of_Value = 0 then
            return N;
         end if;
      end loop;
      return -1;
   end First_Multiple;

   procedure Stop_At (Limit : Integer) is
   begin
      for (N) of Count (100) loop
         if N = Limit then
            Put_Line ("  stop at" & Integer'Image (N));
            return;
         end if;
      end loop;
      Put_Line ("  WRONG");
   end Stop_At;

begin
   Put_Line ("exit");
   for (N) of Count (5) loop
      exit when N = 3;
      Put_Line (Integer'Image (N));
   end loop;

   Put_Line ("exit from an outer loop");
   Outer :
   for (I) of Count (3) loop
      for (J) of Count (3) loop
         Put_Line (Integer'Image (I) & Integer'Image (J));
         exit Outer when I * J = 2;
      end loop;
   end loop Outer;

   Put_Line ("return");
   Put_Line (Integer'Image (First_Multiple (7, 10)));
   Put_Line (Integer'Image (First_Multiple (7, 3)));
   Stop_At (4);

   Put_Line ("goto");
   for (I) of Count (3) loop
      if I = 2 then
         goto Continue;
      end if;
      Put_Line (Integer'Image (I));
      <<Continue>> null;
   end loop;
   for (I) of Count (3) loop
      if I = 2 then
         goto Done;
      end if;
   end loop;
   Put_Line ("  WRONG");
   <<Done>>

   Put_Line ("exception");
   begin
      for (N) of Count (2) loop
         raise Program_Error with "from the body";
      end loop;
   exception
      when Program_Error =>
         Put_Line ("handled");
   end;

   Put_Line ("exit from an inner loop only");
   for (N) of Count (2) loop
      for K in 1 .. 10 loop
         exit when K > N;
         Put_Line (Integer'Image (K));
      end loop;
   end loop;
end Leaving;
