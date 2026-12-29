--  Tampering with trees (RM A.18.10)
with Ada.Containers.Indefinite_Multiway_Trees;
with Ada.Text_IO; use Ada.Text_IO;

procedure Trees is

   package Strings is
     new Ada.Containers.Indefinite_Multiway_Trees (String);
   use Strings;

   function Filled return Tree is
   begin
      return Result : Tree do
         Result.Append_Child (Result.Root, "a");
         Result.Append_Child (Result.Root, "b");
         Result.Append_Child (First_Child (Result.Root), "c");
      end return;
   end Filled;

   A, B : Tree;
   P    : Cursor;

   type Operation is
     (Do_Replace, Do_Swap, Do_Insert, Do_Prepend, Do_Append,
      Do_Delete_Leaf, Do_Copy_Subtree, Do_Splice_Subtree,
      Do_Splice_Children, Do_Splice_From, Do_Assign, Do_Move_To,
      Do_Move_From, Do_Delete_Subtree, Do_Delete_Children,
      Do_Clear, Do_Assignment);

   procedure Try (Op : Operation) is
   begin
      case Op is
         when Do_Replace =>
            A.Replace_Element (First_Child (A.Root), "other");
         when Do_Swap =>
            A.Swap (First_Child (A.Root), Last_Child (A.Root));
         when Do_Insert =>
            A.Insert_Child (A.Root, No_Element, "new");
         when Do_Prepend =>
            A.Prepend_Child (A.Root, "new");
         when Do_Append =>
            A.Append_Child (A.Root, "new");
         when Do_Delete_Leaf =>
            P := Last_Child (A.Root);
            A.Delete_Leaf (P);
         when Do_Copy_Subtree =>
            A.Copy_Subtree (A.Root, No_Element, First_Child (B.Root));
         when Do_Splice_Subtree =>
            A.Splice_Subtree
              (A.Root, No_Element, First_Child (A.Root));
         when Do_Splice_Children =>
            A.Splice_Children (A.Root, No_Element, B, B.Root);
         when Do_Splice_From =>
            B.Splice_Children (B.Root, No_Element, A, A.Root);
         when Do_Assign =>
            A.Assign (B);
         when Do_Move_To =>
            A.Move (B);
         when Do_Move_From =>
            B.Move (A);
         when Do_Delete_Subtree =>
            P := First_Child (A.Root);
            A.Delete_Subtree (P);
         when Do_Delete_Children =>
            A.Delete_Children (A.Root);
         when Do_Clear =>
            A.Clear;
            A := Filled;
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
      Put_Line ("  nodes" & A.Node_Count'Image
                & " " & A.Tampering_With_Cursors_Prohibited'Image
                & " " & A.Tampering_With_Elements_Prohibited'Image);
   end Show;

   procedure Visit (Position : Cursor) is
   begin
      Try (Do_Swap);
      Try (Do_Append);
   end Visit;

   procedure Try_Visit (Number : Positive) is
   begin
      case Number is
         when 1 => A.Iterate (Visit'Access);
         when 2 => Iterate_Subtree (First_Child (A.Root), Visit'Access);
         when 3 => Iterate_Children (A.Root, Visit'Access);
         when 4 => Reverse_Iterate_Children (A.Root, Visit'Access);
         when others =>
            for C in Iterate_Subtree (First_Child (A.Root)) loop
               Visit (C);
            end loop;
      end case;
   exception
      when Program_Error =>
         Put_Line ("Program_Error in Visit" & Number'Image);
   end Try_Visit;

   procedure Look (E : String) is
   begin
      Put_Line ("Query_Element " & E);
      Try_All;
      Show;
   end Look;

begin
   Put_Line ("no iterator");
   A := Filled;
   B := Filled;
   Try_All;
   Show;

   Put_Line ("Iterate");
   A := Filled;
   B := Filled;
   for C in A.Iterate loop
      Try_All;
      Show;
      exit;
   end loop;
   Put_Line ("Iterate_Children");
   A := Filled;
   for C in reverse A.Iterate_Children (A.Root) loop
      Try_All;
      Show;
      exit;
   end loop;
   A := Filled;
   for I in 1 .. 5 loop
      Try_Visit (I);
   end loop;
   Show;
   A := Filled;
   Query_Element (First_Child (A.Root), Look'Access);

   begin
      for C in Filled.Iterate loop
         Put_Line ("not here");
      end loop;
   exception
      when Program_Error =>
         Put_Line ("Program_Error for a temporary");
   end;
   A.Clear;
   Show;
end Trees;
