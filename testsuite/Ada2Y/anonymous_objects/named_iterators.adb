--  A loop uses the iterator object that it is given, rather than a copy
with Ada.Finalization;
with Ada.Iterator_Interfaces;
with Ada.Text_IO; use Ada.Text_IO;

procedure Named_Iterators is

   package Counting is
      function Has_Element (C : Natural) return Boolean is (C /= 0);
      package Interfaces_Of is new Ada.Iterator_Interfaces
        (Natural, Has_Element);
      type Iterator is new Ada.Finalization.Limited_Controlled
        and Interfaces_Of.Reversible_Iterator with record
         Last : Natural := 0;
      end record;
      overriding procedure Finalize (I : in out Iterator);
      overriding function First (I : Iterator) return Natural is
        (if I.Last = 0 then 0 else 1);
      overriding function Last (I : Iterator) return Natural is (I.Last);
      overriding function Next
        (I : Iterator; C : Natural) return Natural is
        (if C = I.Last then 0 else C + 1);
      overriding function Previous
        (I : Iterator; C : Natural) return Natural is (C - 1);

      package Makers is
         function Up_To
           (N : Natural) return Interfaces_Of.Reversible_Iterator'Class;
      end Makers;
   end Counting;

   package body Counting is
      overriding procedure Finalize (I : in out Iterator) is
      begin
         if I.Last > 0 then
            Put_Line ("  finalize" & I.Last'Image);
         end if;
      end Finalize;

      package body Makers is
         function Up_To
           (N : Natural) return Interfaces_Of.Reversible_Iterator'Class is
         begin
            return I : Iterator do
               I.Last := N;
            end return;
         end Up_To;
      end Makers;
   end Counting;

   use Counting;
   use Counting.Makers;

   type Pair is limited record
      Left, Right : Iterator;
   end record;

   procedure Walk (I : Interfaces_Of.Forward_Iterator'Class) is
   begin
      for C in I loop
         Put_Line ("  parameter" & C'Image);
      end loop;
   end Walk;

begin
   Put_Line ("call");
   for C in Up_To (2) loop
      Put_Line ("  at" & C'Image);
   end loop;

   Put_Line ("object");
   declare
      I : Interfaces_Of.Reversible_Iterator'Class := Up_To (3);
   begin
      for C in I loop
         Put_Line ("  at" & C'Image);
      end loop;
      for C in reverse I loop
         Put_Line ("  back at" & C'Image);
      end loop;
   end;

   Put_Line ("renaming");
   declare
      I : Interfaces_Of.Reversible_Iterator'Class renames Up_To (2);
   begin
      for C in I loop
         for D in I loop
            Put_Line ("  at" & C'Image & D'Image);
         end loop;
      end loop;
      Walk (I);
   end;

   Put_Line ("component");
   declare
      P : Pair;
   begin
      P.Left.Last := 1;
      P.Right.Last := 2;
      Walk (P.Right);
      declare
         R : Iterator renames P.Left;
      begin
         for C in R loop
            Put_Line ("  at" & C'Image);
         end loop;
      end;
   end;
   Put_Line ("end");
end Named_Iterators;
