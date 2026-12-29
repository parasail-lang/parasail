--  While a reference to an element exists, tampering with elements, and so
--  with cursors, is prohibited (RM A.18.2 (147.3/3 .. 147.17/3))
with Ada.Containers.Indefinite_Doubly_Linked_Lists;
with Ada.Containers.Indefinite_Hashed_Maps;
with Ada.Containers.Indefinite_Multiway_Trees;
with Ada.Containers.Indefinite_Ordered_Maps;
with Ada.Containers.Indefinite_Ordered_Sets;
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Vectors;
with Ada.Strings.Hash;
with Ada.Text_IO; use Ada.Text_IO;

procedure References is

   package Integers is new Ada.Containers.Vectors (Positive, Integer);
   package Strings is new Ada.Containers.Indefinite_Vectors (Positive, String);
   package Lists is new Ada.Containers.Indefinite_Doubly_Linked_Lists (String);
   package Hashed is new Ada.Containers.Indefinite_Hashed_Maps
     (String, String, Ada.Strings.Hash, "=");
   package Ordered is new Ada.Containers.Indefinite_Ordered_Maps
     (String, String);
   package Sets is new Ada.Containers.Indefinite_Ordered_Sets (String);
   package Trees is new Ada.Containers.Indefinite_Multiway_Trees (String);

   V : Integers.Vector;
   T : Strings.Vector;
   L : Lists.List;
   H : Hashed.Map;
   M : Ordered.Map;
   S : Sets.Set;
   R : Trees.Tree;
   N : Integer;

   type Operation is
     (Append_Own, Append_Own_Sum, Append_Element, Append_Own_String,
      Assign_Own, Assign_Own_String, Append_Afterwards, Replace_By_Own,
      Append_In_If, Append_In_Case, Append_Renamed, Append_In_Range_Loop,
      List_Loop, Hashed_Loop, Hashed_Insert, Ordered_Insert, Ordered_Replace,
      Set_Loop, Tree_Loop);

   procedure Try (Op : Operation) is
   begin
      case Op is
         when Append_Own =>
            V.Append (V (1));
         when Append_Own_Sum =>
            V.Append (V (1) + 1);
         when Append_Element =>
            V.Append (V.Element (1));
         when Append_Own_String =>
            T.Append (T (1) (1 .. 1));
         when Assign_Own =>
            V (1) := V (2);
         when Assign_Own_String =>
            T (1) := T (2) (1 .. 2);
         when Append_Afterwards =>
            N := V (1);
            V.Append (N);
         when Replace_By_Own =>
            T.Replace_Element (1, T (2) (1 .. 1));
         when Append_In_If =>
            if V (1) > 0 then
               V.Append (5);
            end if;
         when Append_In_Case =>
            case V (2) is
               when others => V.Append (6);
            end case;
         when Append_Renamed =>
            declare
               E : String renames T (1);
            begin
               T.Append (E);
            end;
         when Append_In_Range_Loop =>
            for I in 1 .. V (1) loop
               V.Append (I);
            end loop;
         when List_Loop =>
            for E of L loop
               L.Replace_Element (L.First, "other");
            end loop;
         when Hashed_Loop =>
            for E of H loop
               E (1) := '*';
               H.Replace ("a", "other");
            end loop;
         when Hashed_Insert =>
            H.Insert ("b", H ("a") (1 .. 1));
         when Ordered_Insert =>
            M.Insert ("b", M ("a") (1 .. 1));
         when Ordered_Replace =>
            M.Replace ("a", M ("a") (1 .. 1));
         when Set_Loop =>
            for E of S loop
               S.Include (E);
            end loop;
         when Tree_Loop =>
            for E of R loop
               R.Replace_Element (Trees.First_Child (R.Root), "other");
            end loop;
      end case;
      Put_Line (Op'Image & ": allowed");
   exception
      when Program_Error =>
         Put_Line (Op'Image & ": Program_Error");
   end Try;

   procedure Change (E : in out String) is
   begin
      E (E'First) := '!';
      Try (Replace_By_Own);
      T.Delete_Last;
   exception
      when Program_Error =>
         Put_Line ("Program_Error in Change");
   end Change;

begin
   V.Append (1);
   V.Append (2);
   T.Append ("ab");
   T.Append ("cd");
   L.Append ("list");
   H.Insert ("a", "hashed");
   M.Insert ("a", "ordered");
   S.Insert ("set");
   R.Append_Child (R.Root, "tree");

   for Op in Operation loop
      Try (Op);
   end loop;
   Change (T (1));
   Put_Line (T (1) & " " & H ("a") & " " & M ("a"));

   --  A copy of a reference counts as well
   declare
      First  : constant Strings.Reference_Type := T.Reference (1);
      Second : constant Strings.Reference_Type := First;
   begin
      Second.Element (2) := '?';
      Put_Line (First.Element.all);
      T.Clear;
   exception
      when Program_Error =>
         Put_Line ("Program_Error for a copy");
   end;

   --  An integer is replaced in its place
   for E of V loop
      V.Replace_Element (1, 7);
      V.Swap (1, 2);
      exit;
   end loop;
   Put_Line (V.Element (1)'Image & V.Element (2)'Image);

   --  All marks are gone, also after a parallel loop
   for I in 1 .. 100 loop
      V.Append (I);
   end loop;
   parallel for E of V loop
      E := E + 1;
   end loop;
   Put_Line (V.Tampering_With_Cursors_Prohibited'Image
             & " " & T.Tampering_With_Elements_Prohibited'Image
             & " " & L.Tampering_With_Cursors_Prohibited'Image
             & " " & H.Tampering_With_Elements_Prohibited'Image
             & " " & M.Tampering_With_Elements_Prohibited'Image
             & " " & S.Tampering_With_Cursors_Prohibited'Image
             & " " & R.Tampering_With_Elements_Prohibited'Image);
   T.Clear;
   V.Clear;
end References;
