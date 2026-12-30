--  A loop over the elements of a container has one stable view
with Ada.Containers.Indefinite_Vectors;
with Ada.Containers.Ordered_Maps;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Loops is

   package Number_Lists is new Ada.Containers.Vectors (Positive, Integer);
   package Rows is
     new Ada.Containers.Vectors (Positive, Number_Lists.Vector,
                                 Number_Lists."=");
   package Maps is new Ada.Containers.Ordered_Maps (Integer, Character);

   package Shapes is
      type Shape is tagged record Size : Integer := 1; end record;
      function Area (S : Shape) return Integer is (S.Size);
      type Square is new Shape with null record;
      overriding function Area (S : Square) return Integer is
        (S.Size * S.Size);
   end Shapes;
   package Shape_Lists is
     new Ada.Containers.Indefinite_Vectors
       (Positive, Shapes.Shape'Class, Shapes."=");

   type Cabinet is record
      Drawer : Number_Lists.Vector := [1, 2];
   end record;
   type Cabinet_Access is access Cabinet;

   function Numbers return Number_Lists.Vector is ([7, 8, 9]);

   function Sum (List : Number_Lists.Vector) return Integer is
      Result : Integer := 0;
   begin
      for Number of List loop
         Result := @ + Number;
      end loop;
      return Result;
   end Sum;

   procedure Double (List : in out Number_Lists.Vector) is
   begin
      for Number of List loop
         Number := 2 * @;
      end loop;
   end Double;

   procedure Double_All (List : in out Number_Lists.Vector'Class) is
   --  No view here, since the aspect is not inherited by Vector'Class
   begin
      for Number of List loop
         Number := 2 * @;
      end loop;
   end Double_All;

   List    : Number_Lists.Vector := [1, 2, 3, 4];
   Fixed   : constant Number_Lists.Vector := [5, 6];
   Table   : Rows.Vector := [[1, 2], [3], [4, 5, 6]];
   Names   : Maps.Map := [1 => 'a', 2 => 'b'];
   Drawers : constant Cabinet_Access := new Cabinet;
   Three   : array (1 .. 3) of Number_Lists.Vector := [others => [1, 2]];
   Forms   : constant Shape_Lists.Vector :=
     [Shapes.Shape'(Size => 3), Shapes.Square'(Size => 3)];
   Total   : Integer := 0;
   Ends    : Natural := 0;
begin
   Double (List);
   Double_All (List);
   Put_Line (List'Image & Sum (List)'Image & Sum (Fixed)'Image);

   --  The container cannot be changed in the loop, also after the last use
   --  of the element
   for Number of List loop
      begin
         Total := @ + Number;
         List.Append (Number);
      exception
         when Program_Error => Ends := @ + 1;
      end;
      begin
         List.Replace_Element (1, 0);
      exception
         when Program_Error => Ends := @ + 100;
      end;
   end loop;
   Put_Line (Total'Image & Ends'Image);
   List.Append (5);

   for Number of Numbers loop
      Put (Number'Image);
   end loop;
   for Number of reverse Drawers.Drawer loop
      Number := @ + 10;
      Put (Number'Image);
   end loop;
   for Number of Drawers.all.Drawer when Number > 11 loop
      Put (Number'Image);
   end loop;
   for Number of Three (2) loop
      Number := 0;
   end loop;
   New_Line;
   Put_Line (Three (1)'Image & Three (2)'Image);

   for Row of Table loop
      for Number of Row loop
         Number := -Number;
      end loop;
      Row.Append (Integer (Row.Length));
   end loop;
   Put_Line (Table'Image);

   for Name of Names loop
      Name := Character'Succ (Name);
   end loop;
   for Name of Names loop
      Put (Name);
   end loop;
   for Form of Forms loop
      Put (Form.Area'Image);
   end loop;
   New_Line;

   Put_Line
     (Boolean'Image (for all Number of List => Number > 0)
      & Boolean'Image (for some Number of Fixed => Number = 6)
      & Integer'Image ([for Number of Fixed => 10 * Number]'Reduce ("+", 0))
      & Integer'Image (Fixed'Reduce ("+", 0)));
   declare
      Copy : constant Number_Lists.Vector :=
        [for Number of List when Number > 4 => Number + 1];
   begin
      Put_Line (Copy'Image);
   end;

   parallel for Number of List loop
      Number := 2 * @;
   end loop;
   Put_Line (List'Image);

   Search :
   for Number of List loop
      for Other of List loop
         exit Search when Number + Other = 26;
      end loop;
   end loop Search;
   List.Clear;
   Put_Line (List.Length'Image);
end Loops;
