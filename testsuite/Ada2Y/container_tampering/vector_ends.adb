--  A vector that is finalized or assigned to while there is an iterator over
--  it: finalization is tampering with cursors (RM A.18.2 (91..95))
with Ada.Containers.Vectors;
with Ada.Finalization;
with Ada.Text_IO; use Ada.Text_IO;

procedure Vector_Ends is

   type Item is new Ada.Finalization.Controlled with record
      N : Integer := 0;
   end record;
   overriding procedure Finalize (Object : in out Item);

   Verbose : Boolean := False;

   overriding procedure Finalize (Object : in out Item) is
   begin
      if Verbose and Object.N /= 0 then
         Put_Line ("  finalize" & Object.N'Image);
      end if;
   end Finalize;

   package Items is new Ada.Containers.Vectors (Positive, Item);
   use Items;

   function Filled (N : Natural) return Vector is
   begin
      return Result : Vector do
         for I in 1 .. N loop
            Result.Append
              (Item'(Ada.Finalization.Controlled with N => I));
         end loop;
      end return;
   end Filled;

   procedure Loop_Over_Temporary (N : Natural) is
   begin
      --  The vector is finalized when the iterator has been created
      for C in Filled (N).Iterate loop
         Put_Line ("  element" & Element (C).N'Image);
      end loop;
      Put_Line ("  no exception");
   exception
      when Program_Error =>
         Put_Line ("  Program_Error");
   end Loop_Over_Temporary;

   A     : Vector := Filled (2);
   Count : Natural := 0;

begin
   Verbose := True;
   Put_Line ("a temporary");
   Loop_Over_Temporary (2);
   Put_Line ("an empty temporary");
   Loop_Over_Temporary (0);

   Put_Line ("a loop over the elements of a temporary");
   for E of Filled (2) loop
      Put_Line ("  element" & E.N'Image);
   end loop;

   Put_Line ("assignment in a loop");
   begin
      for C in A.Iterate loop
         Count := Count + 1;
         A := Filled (3);
      end loop;
   exception
      when Program_Error =>
         Put_Line ("  Program_Error");
   end;
   Put_Line (Count'Image & " " & A.Tampering_With_Cursors_Prohibited'Image);

   Put_Line ("assignment after the loop");
   A := Filled (1);
   Put_Line (A.Length'Image);
   Put_Line ("end");
end Vector_Ends;
