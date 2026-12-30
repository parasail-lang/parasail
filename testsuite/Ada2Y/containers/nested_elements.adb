--  Element loops over containers of containers, and over constant ones
with Ada.Containers.Vectors, Ada.Text_IO; use Ada.Text_IO;
procedure Nested_Elements is
   package Integers is new Ada.Containers.Vectors (Positive, Integer);
   use type Integers.Vector;
   package Lists is new Ada.Containers.Vectors (Positive, Integers.Vector);
   type Arr is array (1 .. 2) of Integers.Vector;
   L : Lists.Vector := [[1, 2], [3]];
   A : Arr := [[1, 2], [3]];
   K : constant Arr := A;
   Sum : Integer := 0;
   function Show (V : Integers.Vector) return String is
     (V.First_Element'Image & V.Last_Element'Image & V.Length'Image & ";");
   procedure Bump (V : in out Integers.Vector) is
   begin
      for X of V loop X := X * 10; end loop;
   end Bump;
begin
   for E of L loop for F of E loop F := F + 1; end loop; end loop;
   Put_Line (Show (L (1)) & Show (L (2)));
   for E of A loop for F of E loop F := F + 1; end loop;
      Bump (E); E (1) := 0; end loop;
   Put_Line (Show (A (1)) & Show (A (2)));
   for E of K loop for F of E loop Sum := Sum + F; end loop;
      Sum := Sum + E (1); end loop;
   Put_Line (Sum'Image);
   for E of L loop Bump (E); E (1) := 0; E.Append (5); end loop;
   for E of L loop for F of reverse E loop Put (F'Image); end loop; end loop;
   New_Line;
   declare
      R : Integers.Vector renames L (1);
      R2 : Integer renames L (1) (2);
   begin
      R (1) := 77; R2 := 78;
      for F of R loop F := F + 1; end loop;
      Put_Line (Show (L (1)));
   end;
   Put_Line (Boolean'Image (for all E of A => (for some F of E => F = 0)));
   Put_Line (Boolean'Image (for all E of L => (for some F of E => F = 5)));
end Nested_Elements;
