with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors; use Ada.Containers;
procedure Vectors is
   type Point is record X, Y : Integer := 0; end record;
   package PV is new Ada.Containers.Vectors (Natural, Point);
   use PV;
   V, W : Vector;
   C, D : Cursor;
   procedure Show (T : String; V : Vector) is
   begin
      Put (T);
      for P of V loop Put (Integer'Image (P.X) & "," & Integer'Image (P.Y));
      end loop;
      New_Line;
   end Show;
   procedure Bump (P : in out Point) is begin P.X := P.X + 100; end Bump;
   procedure Print (C : Cursor) is
   begin
      Put (Extended_Index'Image (To_Index (C)) & ":"
        & Integer'Image (V (C).X));
   end Print;
begin
   for I in 1 .. 4 loop V.Append (Point'(I, I * I)); end loop;
   Show ("start", V);
   for P of V loop P.Y := P.Y + 1; end loop;
   Show ("incremented", V);
   V (0).X := 50;
   V.Reference (1).Y := 51;
   Show ("component", V);
   V.Update_Element (2, Bump'Access);
   Show ("update", V);
   for P of reverse V loop Put (Integer'Image (P.X)); end loop; New_Line;
   for C in V.Iterate loop Print (C); end loop; New_Line;
   for C in reverse V.Iterate loop V (C).Y := To_Index (C); end loop;
   Show ("cursor", V);
   V.Iterate (Print'Access); New_Line;
   V.Reverse_Iterate (Print'Access); New_Line;
   W := V;
   W.Swap (0, 3);
   W.Reverse_Elements;
   Show ("W", W); Show ("V", V);
   V.Insert (1, W);
   Show ("insert", V);
   C := V.Find ((50, 0), V.First);
   Put_Line (Boolean'Image (Has_Element (C)) & To_Index (C)'Image);
   C := V.To_Cursor (2);
   V.Insert (C, (7, 7), D, 2);
   Put_Line (To_Index (D)'Image & V.Length'Image);
   V.Delete (D, 2);
   Put_Line (Boolean'Image (D = No_Element));
   V.Delete_First (2); V.Delete_Last;
   Show ("delete", V);
   V.Set_Length (2); Show ("length", V);
   W.Move (V); Show ("moved", W); Put_Line (V.Length'Image);
   V := W & W & Point'(1, 2);
   Show ("concat", V);
   Put_Line (V.Last_Element.Y'Image & V.First_Element.X'Image
     & V.Last_Index'Image);
   Put_Line (V.Reverse_Find_Index (Point'(1, 2))'Image
     & V.Find_Index (Point'(9, 9))'Image);
   begin V.Delete (77);
   exception when Constraint_Error => Put_Line ("CE");
   end;
   begin D := W.First;
      V.Replace_Element (D, (0, 0));
   exception when Program_Error => Put_Line ("PE");
   end;
   V := To_Vector (Point'(3, 3), 3); Show ("to_vector", V);
   V.Clear; Put_Line (V.Last_Index'Image & V.Is_Empty'Image);
end Vectors;
