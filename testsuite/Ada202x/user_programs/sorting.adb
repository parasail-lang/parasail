--  Vectors

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;

procedure Sorting is
   package Integer_Vectors is new Ada.Containers.Vectors
     (Index_Type => Positive, Element_Type => Integer);
   use Integer_Vectors;
   package Sorting is new Integer_Vectors.Generic_Sorting;

   V, W : Vector;
   C : Cursor;

   procedure Print (Title : String; V : Vector) is
   begin
      Put (Title & ":");
      for Element of V loop
         Put (Integer'Image (Element));
      end loop;
      New_Line;
   end Print;

begin
   for I in 1 .. 8 loop
      V.Append (I * 7 mod 10);
   end loop;
   Print ("before", V);
   Sorting.Sort (V);
   Print ("after", V);
   V.Insert (Before => 3, New_Item => 100);
   V.Delete (1);
   V.Prepend (-1);
   V (2) := V (2) * 2;
   Print ("changed", V);
   for I in V.First_Index .. V.Last_Index loop
      V.Replace_Element (I, V.Element (I) + 1);
   end loop;
   W := V & 55;
   Print ("copy", W);
   C := W.Find (101);
   if C /= No_Element then
      Put_Line ("found at" & Positive'Image (To_Index (C)));
   end if;
   Put_Line (Boolean'Image (V = W) & Boolean'Image (W.Contains (55))
             & Ada.Containers.Count_Type'Image (W.Length));
   C := V.First;
   while Has_Element (C) loop
      Put (Integer'Image (Element (C)));
      Next (C);
   end loop;
   New_Line;
   V.Clear;
   Put_Line (Boolean'Image (V.Is_Empty));
   begin
      Put_Line (Integer'Image (V.Element (1)));
   exception
      when Constraint_Error => Put_Line ("no element");
   end;
end Sorting;
