with Ada.Text_IO; use Ada.Text_IO;
--  Delta aggregates for records
procedure Record_Types is
   type Kind is (Letter, Box);
   type Address is record
      Street, Number : Integer := 1;
      City           : Character := 'A';
   end record;
   type Parcel (What : Kind) is record
      Weight : Integer := 0;
      To     : Address;
      Name   : String (1 .. 3) := (others => '-');
      case What is
         when Letter => Pages : Integer := 1;
         when Box    => Height, Width : Integer := 2;
      end case;
   end record;

   function Image (A : Address) return String is
     (A.Street'Image & A.Number'Image & ' ' & A.City);
   function Image (P : Parcel) return String is
     (P.What'Image & P.Weight'Image & Image (P.To) & ' ' & P.Name
      & (if P.What = Box then P.Height'Image & P.Width'Image
         else P.Pages'Image));

   --  A function that has a delta aggregate as its result, and one in
   --  a postcondition
   function Moved (P : Parcel; City : Character) return Parcel is
     (P with delta To => (P.To with delta City => City));
   procedure Add (P : in out Parcel; Weight : Natural)
     with Post => P = (P'Old with delta Weight => P'Old.Weight + Weight);
   procedure Add (P : in out Parcel; Weight : Natural) is
   begin
      P.Weight := P.Weight + Weight;
   end Add;

   type Vector is record X, Y : Integer; end record;
   function Scale (V : Vector; By : Integer) return Vector is
     (V with delta X => V.X * By, Y => V.Y * By);
   function "+" (V : Vector; W : Vector) return Vector is
     (V with delta X => V.X + W.X, Y => V.Y + W.Y);

   type Choice (What : Kind := Letter) is record
      Num : Integer := 1;
      case What is
         when Letter => L : Integer := 2;
         when Box    => B : Integer := 3;
      end case;
   end record;

   C    : Choice;
   D    : constant Choice := (Box, 4, 5);
   Home : constant Address := (1, 2, 'B');
   P    : Parcel (Letter) := (Letter, 5, Home, "Ann", 7);
   Q    : constant Parcel (Box) := (Box, 9, Home, "Bob", 2, 2);
   V    : Vector := (3, 4);
begin
   Put_Line (Image (Address'(Home with delta Street | Number => 5)));
   Put_Line (Image (Address'(Home with delta City => 'Z')));
   Put_Line (Image (Parcel'(P with delta Pages => P.Pages + 1, Weight => 6)));
   Put_Line (Image (Parcel'(Q with delta Width => 8, Name => "Cyd")));
   Put_Line (Image (Moved (P, 'X')));
   Add (P, 10);
   Put_Line (Image (P));
   P := (P with delta To => Home, Name => P.Name (3) & P.Name (1 .. 2));
   Put_Line (Image (P));
   --  All of the values are computed before the variable changes
   V := (V with delta X => V.Y, Y => V.X);
   Put_Line (V.X'Image & V.Y'Image);
   V := (V + (V with delta X => 0)) + Scale ((V with delta Y => 1), 10);
   Put_Line (V.X'Image & V.Y'Image);
   for I in 1 .. 3 loop
      V := (V with delta X => @.X + I);
   end loop;
   Put_Line (V.X'Image & V.Y'Image);
   begin
      P := (P with delta Name => "Longer");
      Put_Line ("no exception");
   exception
      when Constraint_Error => Put_Line ("wrong length");
   end;
   begin
      C := (C with delta L => 8);
      Put_Line (C.What'Image & C.Num'Image & C.L'Image);
      C := (D with delta Num => 6);       --  another discriminant
      Put_Line (C.What'Image & C.Num'Image & C.B'Image);
      C := (C with delta L => 1);
      Put_Line ("no exception");
   exception
      when Constraint_Error => Put_Line ("no such component");
   end;
end Record_Types;
