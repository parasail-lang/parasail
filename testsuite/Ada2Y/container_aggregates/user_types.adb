--  Aggregates of types with the aspect Aggregate, RM 4.3.5
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Doubly_Linked_Lists;
procedure User_Types is

   package Bags is
      type Bag is tagged private
        with Aggregate => (Empty => New_Bag, Add_Unnamed => Add);
      function New_Bag (Size : Natural := 99) return Bag;
      procedure Add (B : in out Bag; Item : Integer);
      function Image (B : Bag) return String;
   private
      type Values is array (1 .. 20) of Integer;
      type Bag is tagged record
         Size, Last : Natural := 0;
         Data : Values;
      end record;
   end Bags;

   package body Bags is
      function New_Bag (Size : Natural := 99) return Bag is
      begin
         return B : Bag do
            B.Size := Size;
         end return;
      end New_Bag;

      procedure Add (B : in out Bag; Item : Integer) is
      begin
         B.Last := B.Last + 1;
         B.Data (B.Last) := Item;
      end Add;

      function Image (B : Bag) return String is
         function Rest (I : Positive) return String is
           (if I > B.Last then "" else B.Data (I)'Image & Rest (I + 1));
      begin
         return "(" & B.Size'Image & ")" & Rest (1);
      end Image;
   end Bags;

   package Other_Bags is
      type Small_Bag is new Bags.Bag with null record;
   end Other_Bags;

   generic
      type Key_Type is private;
      with function Image (K : Key_Type) return String;
   package Maps is
      type Map is private
        with Aggregate => (Empty => None, Add_Named => Insert);
      function None return Map;
      procedure Insert (M : in out Map; Key : Key_Type; Item : Integer);
      function Sum (M : Map) return Integer;
   private
      type Map is record
         Sum : Integer := 0;
      end record;
   end Maps;

   package body Maps is
      function None return Map is (Sum => 0);
      procedure Insert (M : in out Map; Key : Key_Type; Item : Integer) is
      begin
         Put (" " & Image (Key) & " =>" & Item'Image & ";");
         M.Sum := M.Sum + Item;
      end Insert;
      function Sum (M : Map) return Integer is (M.Sum);
   end Maps;

   subtype Code is String (1 .. 3);
   function Same (C : Code) return String is (C);
   package Code_Maps is new Maps (Code, Same);
   type Color is (Red, Green, Blue);
   package Color_Maps is new Maps (Color, Color'Image);

   package Vectors is
      type Index is range 5 .. 20;
      type Vector is private
        with Aggregate => (Empty => None, Add_Unnamed => Append,
                           New_Indexed => Create, Assign_Indexed => Set);
      function None return Vector;
      procedure Append (V : in out Vector; Item : Character);
      function Create (First, Last : Index) return Vector;
      procedure Set (V : in out Vector; Place : Index; Item : Character);
      function Text (V : Vector) return String;
   private
      type Vector is record
         First : Index := Index'First;
         Last : Index'Base := Index'First - 1;
         Data : String (1 .. 20) := (others => '-');
      end record;
   end Vectors;

   package body Vectors is
      function None return Vector is
         V : Vector;
      begin
         return V;
      end None;
      procedure Append (V : in out Vector; Item : Character) is
      begin
         V.Last := V.Last + 1;
         V.Data (Integer (V.Last)) := Item;
      end Append;
      function Create (First, Last : Index) return Vector is
      begin
         Put (First'Image & " .." & Last'Image & ":");
         return V : Vector do
            V.First := First;
            V.Last := Last;
         end return;
      end Create;
      procedure Set (V : in out Vector; Place : Index; Item : Character) is
      begin
         V.Data (Integer (Place)) := Item;
      end Set;
      function Text (V : Vector) return String is
        (V.Data (Integer (V.First) .. Integer (V.Last)));
   end Vectors;

   use Bags, Code_Maps, Color_Maps, Vectors;

   package Lists is new Ada.Containers.Doubly_Linked_Lists (Integer);
   L : Lists.List;
   B : Bag := [];
   N : Integer := 3;
   A : constant array (1 .. 3) of Integer := (7, 8, 9);
begin
   for I in 1 .. 4 loop
      L.Append (I * 10);
   end loop;

   Put_Line ("Add_Unnamed:");
   Put_Line (B.Image);
   B := [N, N * N, -1];
   Put_Line (B.Image);
   Put_Line (Image ([for I in 1 .. N => I * I]));
   Put_Line (Image ([for I in reverse 1 .. N => I, for I in 1 .. 2 => -I]));
   Put_Line (Image ([for I in 1 .. N when I /= 2 => I]));
   Put_Line (Image ([for X of A => X + 1, for C in Color => Color'Pos (C)]));
   Put_Line (Image ([for X of L when X /= 20 => X]));
   Put_Line (Image ([for C in L.Iterate => Lists.Element (C) + 1]));
   Put_Line (Image (Bag (Other_Bags.Small_Bag'[4, 5])));
   for K in 0 .. 2 loop
      B := (case K is
              when 0 => [], when 1 => (if N = 3 then [1] else [2, 3]),
              when others => [for I in 1 .. K => I]);
      declare
         First : constant Bag := (if K = 0 then B else Bag'([0, 0]));
      begin
         Put_Line (B.Image & ";" & First.Image);
      end;
   end loop;

   Put_Line ("Add_Named:");
   declare
      M : Code_Maps.Map := ["BOS" => 6, "MUC" | "ZRH" => N];
   begin
      Put_Line (Sum (M)'Image);
      M := [for X of A use (1 .. 3 => Character'Val (60 + X)) => X];
      Put_Line (Sum (M)'Image);
      M := ["AND" => 1];
      Put_Line (Sum (M)'Image);
   end;
   Put_Line (Sum (Color_Maps.Map'[Blue => 1, Red => 2])'Image);
   Put_Line (Sum (Color_Maps.Map'[Red .. Green => N])'Image);
   Put_Line (Sum (Color_Maps.Map'[for C in Color when C /= Red
                                    => Color'Pos (C)])'Image);

   Put_Line ("Assign_Indexed:");
   declare
      V : Vector := ['a', 'b'];
   begin
      Put_Line (Text (V));
      V := [6 => 'x', 7 .. 9 => 'y', 5 => 'z'];
      Put_Line (Text (V));
      V := [for I in Index range 8 .. 10 => Character'Val (60 + Integer (I))];
      Put_Line (Text (V));
      V := [for I in Index range Index (N) .. 6 => 'c'];
      Put_Line (Text (V));
   exception
      when Constraint_Error => Put_Line (" Constraint_Error");
   end;
end User_Types;
