--  Tampering with vectors (RM A.18.2)
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;

procedure Vectors is

   package Integers is new Ada.Containers.Vectors (Positive, Integer);
   package Strings is new Ada.Containers.Indefinite_Vectors (Positive, String);
   use Integers, Strings;

   procedure Try (What : String; Action : not null access procedure) is
   begin
      Action.all;
      Put_Line ("  " & What & ": allowed");
   exception
      when Program_Error =>
         Put_Line ("  " & What & ": Program_Error");
   end Try;

   function Filled (N : Natural) return Integers.Vector is
   begin
      return V : Integers.Vector do
         for I in 1 .. N loop
            V.Append (10 * I);
         end loop;
      end return;
   end Filled;

   V, W : Integers.Vector;
   T, U : Strings.Vector;

   procedure Show is
   begin
      Put ("  ");
      for I in 1 .. V.Last_Index loop
         Put (V.Element (I)'Image);
      end loop;
      for I in 1 .. T.Last_Index loop
         Put (" " & T.Element (I));
      end loop;
      New_Line;
   end Show;

   procedure Try_All is
      procedure Append is begin V.Append (1); end Append;
      procedure Append_None is begin V.Append (1, Count => 0); end Append_None;
      procedure Prepend is begin V.Prepend (1); end Prepend;
      procedure Insert is
      begin
         V.Insert (2, New_Item => 1, Count => 1);
      end Insert;
      procedure Delete is begin V.Delete (1); end Delete;
      procedure Delete_First is begin V.Delete_First; end Delete_First;
      procedure Delete_Last is begin V.Delete_Last; end Delete_Last;
      procedure Clear is begin V.Clear; end Clear;
      procedure Set_Length is begin V.Set_Length (1); end Set_Length;
      procedure Reserve is begin V.Reserve_Capacity (100); end Reserve;
      procedure Assign is begin V.Assign (W); end Assign;
      procedure Move_To is begin V.Move (W); end Move_To;
      procedure Move_From is begin W.Move (V); end Move_From;
      procedure Bad_Index is begin V.Delete (99); end Bad_Index;
   begin
      Try ("Append", Append'Access);
      Try ("Append none", Append_None'Access);
      Try ("Prepend", Prepend'Access);
      Try ("Insert", Insert'Access);
      Try ("Delete", Delete'Access);
      Try ("Delete_First", Delete_First'Access);
      Try ("Delete_Last", Delete_Last'Access);
      Try ("Delete with wrong index", Bad_Index'Access);
      Try ("Clear", Clear'Access);
      Try ("Set_Length", Set_Length'Access);
      Try ("Reserve_Capacity", Reserve'Access);
      Try ("Assign", Assign'Access);
      Try ("Move to", Move_To'Access);
      Try ("Move from", Move_From'Access);
   end Try_All;

   procedure Try_Elements is
      package Sorting is new Strings.Generic_Sorting;
      procedure Replace is begin T.Replace_Element (1, "one"); end Replace;
      procedure Swap is begin T.Swap (1, 2); end Swap;
      procedure Turn is begin T.Reverse_Elements; end Turn;
      procedure Sort is begin Sorting.Sort (T); end Sort;
      procedure Append is begin T.Append ("more"); end Append;
      procedure Merge is begin Sorting.Merge (T, U); end Merge;
   begin
      Try ("Replace_Element", Replace'Access);
      Try ("Swap", Swap'Access);
      Try ("Reverse_Elements", Turn'Access);
      Try ("Sort", Sort'Access);
      Try ("Append", Append'Access);
      Try ("Merge", Merge'Access);
   end Try_Elements;

begin
   V := Filled (3);
   T.Append ("c");
   T.Append ("bb");
   T.Append ("aaa");

   Put_Line ("inside a loop");
   for C in V.Iterate loop
      if Integers.To_Index (C) = 2 then
         Try_All;
         V.Replace_Element (C, 21);
         V.Swap (1, 3);
         Put_Line ("  " & V.Tampering_With_Cursors_Prohibited'Image
                   & V.Tampering_With_Elements_Prohibited'Image);
      end if;
   end loop;
   Show;
   for C in T.Iterate loop
      if Strings.To_Index (C) = 1 then
         Try_Elements;
      end if;
   end loop;
   Show;

   Put_Line ("inside a procedure given to Iterate");
   declare
      procedure Visit (C : Integers.Cursor) is
         procedure Append is begin V.Append (1); end Append;
      begin
         if Integers.To_Index (C) = 1 then
            Try ("Append", Append'Access);
         end if;
      end Visit;
   begin
      V.Iterate (Visit'Access);
      V.Reverse_Iterate (Visit'Access);
   end;

   Put_Line ("inside a procedure given to Update_Element");
   declare
      procedure Change (E : in out String) is
      begin
         Put_Line ("  " & T.Tampering_With_Cursors_Prohibited'Image
                   & T.Tampering_With_Elements_Prohibited'Image);
         Try_Elements;
         E (E'First) := 'x';
      end Change;
      procedure Change_Int (E : in out Integer) is
      begin
         V.Replace_Element (1, 5);
         V.Reverse_Elements;
         E := E + 1;
      end Change_Int;
   begin
      T.Update_Element (1, Change'Access);
      V.Update_Element (1, Change_Int'Access);
   end;
   Show;

   Put_Line ("ways to leave a loop");
   for C in V.Iterate loop
      exit;
   end loop;
   Put_Line ("  " & V.Tampering_With_Cursors_Prohibited'Image);
   begin
      for C in V.Iterate loop
         for D in V.Iterate loop
            raise Constraint_Error;
         end loop;
      end loop;
   exception
      when Constraint_Error => null;
   end;
   Put_Line ("  " & V.Tampering_With_Cursors_Prohibited'Image);
   for E of V loop
      E := E + 1;
   end loop;
   for E of Filled (2) loop
      Put_Line (" " & E'Image);
   end loop;
   V.Append (99);
   Show;

   Put_Line ("an iterator object");
   declare
      Empty : Integers.Vector;
      I : constant Integers.Vector_Iterator_Interfaces.Forward_Iterator'Class
        := Empty.Iterate;
      procedure Append is begin Empty.Append (1); end Append;
   begin
      Try ("Append to an empty vector", Append'Access);
      for C in I loop
         Put_Line ("  not empty");
      end loop;
   end;

   Put_Line ("end");
end Vectors;
