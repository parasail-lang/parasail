--  Tampering with ordered maps and sets (RM A.18.4, A.18.6, A.18.7, A.18.9)
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Text_IO; use Ada.Text_IO;

procedure Ordered is

   package Maps is new Ada.Containers.Indefinite_Ordered_Maps
     (String, String);
   package Sets is new Ada.Containers.Indefinite_Ordered_Sets
     (String);
   use Maps, Sets;

   function Filled return Map is
   begin
      return Result : Map do
         Result.Insert ("a", "1");
         Result.Insert ("b", "2");
         Result.Insert ("c", "3");
      end return;
   end Filled;

   function Filled return Set is
   begin
      return Result : Set do
         Result.Insert ("a");
         Result.Insert ("b");
         Result.Insert ("c");
      end return;
   end Filled;

   M, N : Map;
   S, T : Set;
   P    : Maps.Cursor;
   Q    : Sets.Cursor;

   type Operation is
     (Map_Replace, Map_Replace_At, Map_Insert, Map_Include,
      Map_Exclude, Map_Delete, Map_Delete_At, Map_Delete_First,
      Map_Delete_Last, Map_Assign, Map_Move_To, Map_Move_From,
      Map_Clear, Set_Insert, Set_Include, Set_Replace,
      Set_Replace_At, Set_Exclude, Set_Delete, Set_Delete_At,
      Set_Delete_First, Set_Delete_Last, Set_Union,
      Set_Intersection, Set_Difference, Set_Symmetric, Set_Assign,
      Set_Move_To, Set_Move_From, Set_Clear, Map_Assignment,
      Set_Assignment);

   procedure Try (Op : Operation) is
   begin
      case Op is
         when Map_Replace =>
            M.Replace ("a", "other");
         when Map_Replace_At =>
            M.Replace_Element (M.First, "other");
         when Map_Insert =>
            M.Insert ("new", "n");
         when Map_Include =>
            M.Include ("a", "n");
         when Map_Exclude =>
            M.Exclude ("none");
         when Map_Delete =>
            M.Delete ("b");
         when Map_Delete_At =>
            P := M.First;
            M.Delete (P);
         when Map_Delete_First =>
            M.Delete_First;
         when Map_Delete_Last =>
            M.Delete_Last;
         when Map_Assign =>
            M.Assign (N);
         when Map_Move_To =>
            M.Move (N);
         when Map_Move_From =>
            N.Move (M);
         when Map_Clear =>
            M.Clear;
         when Set_Insert =>
            S.Insert ("new");
         when Set_Include =>
            S.Include ("a");
         when Set_Replace =>
            S.Replace ("a");
         when Set_Replace_At =>
            S.Replace_Element (S.First, "a");
         when Set_Exclude =>
            S.Exclude ("none");
         when Set_Delete =>
            S.Delete ("new");
         when Set_Delete_At =>
            Q := S.First;
            S.Delete (Q);
         when Set_Delete_First =>
            S.Delete_First;
         when Set_Delete_Last =>
            S.Delete_Last;
         when Set_Union =>
            S.Union (T);
         when Set_Intersection =>
            S.Intersection (T);
         when Set_Difference =>
            S.Difference (T);
         when Set_Symmetric =>
            S.Symmetric_Difference (T);
         when Set_Assign =>
            S.Assign (T);
         when Set_Move_To =>
            S.Move (T);
         when Set_Move_From =>
            T.Move (S);
         when Set_Clear =>
            S.Clear;
         when Map_Assignment =>
            M := Filled;
         when Set_Assignment =>
            S := Filled;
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
      Put_Line ("  lengths" & M.Length'Image & S.Length'Image
                & " " & M.Tampering_With_Cursors_Prohibited'Image
                & " " & M.Tampering_With_Elements_Prohibited'Image
                & " " & S.Tampering_With_Cursors_Prohibited'Image);
   end Show;

   procedure Reset is
   begin
      M := Filled;
      N := Filled;
      S := Filled;
      T := Filled;
   end Reset;

   procedure Visit (Position : Maps.Cursor) is
   begin
      M.Replace_Element (Position, "changed");
      M.Insert ("d", "4");
   end Visit;

   procedure Look_At_Set (E : String) is
   begin
      Try_All;
      Show;
   end Look_At_Set;

   procedure Look_At_Map (K : String; E : String) is
   begin
      Query_Element (S.First, Look_At_Set'Access);
   end Look_At_Map;

begin
   Put_Line ("no iterator");
   Reset;
   Try_All;
   Show;

   Put_Line ("Iterate");
   Reset;
   for C in M.Iterate loop
      for D in S.Iterate loop
         Try_All;
         Show;
         exit;
      end loop;
      Show;
      exit;
   end loop;
   Show;
   begin
      M.Iterate (Visit'Access);
   exception
      when Program_Error =>
         Put_Line ("Program_Error in Visit");
   end;

   Put_Line ("Reverse_Iterate");
   Reset;
   begin
      M.Reverse_Iterate (Visit'Access);
   exception
      when Program_Error =>
         Put_Line ("Program_Error in Visit");
   end;
   for C in reverse S.Iterate loop
      Show;
      exit;
   end loop;
   for C in S.Iterate (Start => S.Last) loop
      Show;
   end loop;
   Show;

   Put_Line ("Query_Element");
   Reset;
   Query_Element (M.First, Look_At_Map'Access);
   Show;

   Put_Line ("temporaries");
   begin
      for C in Map'(Filled).Iterate loop
         Put_Line ("not here");
      end loop;
   exception
      when Program_Error =>
         Put_Line ("  Program_Error for a map");
   end;
   begin
      for C in Set'(Filled).Iterate loop
         Put_Line ("not here");
      end loop;
   exception
      when Program_Error =>
         Put_Line ("  Program_Error for a set");
   end;

   Put_Line ("empty containers");
   M.Clear;
   S := Sets.Empty;
   declare
      I : constant Maps.Map_Iterator_Interfaces.Forward_Iterator'Class :=
        M.Iterate;
      J : constant Sets.Set_Iterator_Interfaces.Forward_Iterator'Class :=
        S.Iterate;
   begin
      for C in I loop
         Put_Line ("not empty");
      end loop;
      for C in J loop
         Put_Line ("not empty");
      end loop;
      Show;
      begin
         M.Insert ("a", "1");
      exception
         when Program_Error =>
            Put_Line ("  Program_Error for a map");
      end;
      begin
         S.Insert ("a");
      exception
         when Program_Error =>
            Put_Line ("  Program_Error for a set");
      end;
   end;
   Show;
end Ordered;
