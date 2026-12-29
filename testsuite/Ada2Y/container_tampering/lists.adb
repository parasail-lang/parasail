--  Tampering with lists (RM A.18.3)
with Ada.Containers.Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
with Ada.Text_IO; use Ada.Text_IO;

procedure Lists is

   package Strings is
     new Ada.Containers.Indefinite_Doubly_Linked_Lists (String);
   package Integers is new Ada.Containers.Doubly_Linked_Lists (Integer);
   use Strings;
   package Sorting is new Strings.Generic_Sorting;

   function Filled return List is
   begin
      return Result : List do
         Result.Append ("b");
         Result.Append ("a");
         Result.Append ("c");
      end return;
   end Filled;

   A, B : List;
   P    : Cursor;

   type Operation is
     (Do_Replace, Do_Swap, Do_Append, Do_Append_None, Do_Prepend,
      Do_Insert, Do_Delete, Do_Delete_First, Do_Delete_Last,
      Do_Reverse, Do_Swap_Links, Do_Splice_List, Do_Splice_From,
      Do_Splice_Element, Do_Sort, Do_Merge, Do_Assign, Do_Move_To,
      Do_Move_From, Do_Clear, Do_Assignment);

   procedure Try (Op : Operation) is
   begin
      case Op is
         when Do_Replace =>
            A.Replace_Element (A.First, "other");
         when Do_Swap =>
            A.Swap (A.First, A.Last);
         when Do_Append =>
            A.Append ("new");
         when Do_Append_None =>
            A.Append ("new", Count => 0);
         when Do_Prepend =>
            A.Prepend ("new");
         when Do_Insert =>
            A.Insert (No_Element, "new", Count => 1);
         when Do_Delete =>
            P := A.First;
            A.Delete (P);
         when Do_Delete_First =>
            A.Delete_First;
         when Do_Delete_Last =>
            A.Delete_Last;
         when Do_Reverse =>
            A.Reverse_Elements;
         when Do_Swap_Links =>
            A.Swap_Links (A.First, A.Last);
         when Do_Splice_List =>
            A.Splice (No_Element, B);
         when Do_Splice_From =>
            B.Splice (No_Element, A);
         when Do_Splice_Element =>
            A.Splice (A.First, A.Last);
         when Do_Sort =>
            Sorting.Sort (A);
         when Do_Merge =>
            Sorting.Merge (A, B);
         when Do_Assign =>
            A.Assign (B);
         when Do_Move_To =>
            A.Move (B);
         when Do_Move_From =>
            B.Move (A);
         when Do_Clear =>
            A.Clear;
         when Do_Assignment =>
            A := Filled;
      end case;
   end Try;

   procedure Try_All is
   begin
      for Op in Operation loop
         begin
            Try (Op);
            Put_Line ("  " & Op'Image & ": allowed");
         exception
            when Program_Error =>
               Put_Line ("  " & Op'Image & ": Program_Error");
            when Constraint_Error =>
               Put_Line ("  " & Op'Image & ": Constraint_Error");
         end;
      end loop;
   end Try_All;

   procedure Show is
   begin
      Put (" ");
      for E of A loop
         Put (" " & E);
      end loop;
      Put_Line (" " & A.Tampering_With_Cursors_Prohibited'Image
                & " " & A.Tampering_With_Elements_Prohibited'Image);
   end Show;

   procedure Visit (Position : Cursor) is
   begin
      if Position = A.First then
         Try (Do_Append);
      end if;
   end Visit;

   procedure Look (E : String) is
   begin
      Put_Line ("Query_Element " & E);
      Try_All;
      Show;
   end Look;

   Numbers : Integers.List;

   procedure Change (N : in out Integer) is
   begin
      Numbers.Replace_Element (Numbers.First, 10);
      Numbers.Swap (Numbers.First, Numbers.Last);
      N := N + 1;
   end Change;

begin
   Put_Line ("no iterator");
   B.Append ("z");
   A := Filled;
   Try_All;
   Show;

   A := Filled;
   B := Filled;
   Put_Line ("Iterate");
   for C in A.Iterate loop
      Try_All;
      Show;
      exit;
   end loop;
   A := Filled;
   for C in A.Iterate (Start => A.Last) loop
      Try (Do_Swap);
      Try (Do_Append);
   end loop;
exception
   when Program_Error =>
      Put_Line ("Program_Error in a partial loop");
      Show;
      for Forward in Boolean loop
         begin
            if Forward then
               A.Iterate (Visit'Access);
            else
               A.Reverse_Iterate (Visit'Access);
            end if;
         exception
            when Program_Error =>
               Put_Line ("Program_Error in Visit");
         end;
      end loop;
      Query_Element (A.First, Look'Access);
      Show;

      Numbers.Append (1);
      Numbers.Append (2);
      Numbers.Update_Element (Numbers.First, Change'Access);
      for N of Numbers loop
         Put (N'Image);
      end loop;
      New_Line;

      begin
         for C in Filled.Iterate loop
            Put_Line ("not here");
         end loop;
      exception
         when Program_Error =>
            Put_Line ("Program_Error for a temporary");
      end;

      declare
         Empty : List;
         I     : constant List_Iterator_Interfaces.Forward_Iterator'Class :=
           Empty.Iterate;
      begin
         for C in I loop
            Put_Line ("not empty");
         end loop;
         Empty.Append ("new");
      exception
         when Program_Error =>
            Put_Line ("Program_Error for an empty list");
      end;
end Lists;
