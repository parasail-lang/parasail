--  Default images of arrays and records.  See also shapes.ads.

with Ada.Text_IO; use Ada.Text_IO;
with Shapes; use Shapes;
procedure Composites is
   type Color is (Red, Amber, Green);
   type Vec is array (Integer range <>) of Integer;
   type Light is array (Color) of Boolean;
   type Matrix is array (Positive range <>, Color range <>) of Integer;
   type Rec is record
      A : Integer := 3;
      B : Color := Green;
   end record;
   type Variant (D : Color := Red; N : Integer := 2) is record
      V : Vec (1 .. N) := (others => 4);
      case D is
         when Red =>
            R : Rec;
         when others =>
            S : String (1 .. 2) := "ab";
            T : Character := 'c';
      end case;
   end record;
   type Nothing is null record;
   type Recs is array (Positive range <>) of Rec;
   type Vecs is array (Positive range <>) of Vec (2 .. 3);
   subtype Small is Integer range 1 .. 9;
   type Digit_List is array (Small range <>) of Small;
   type Letter is ('a', 'b', None);
   type Word is array (Positive range <>) of Letter;
   type New_Rec is new Rec;
   type New_Vec is new Vec (0 .. 1);
   type List is record
      Next : access List;
      Item : Float := 1.5;
   end record;

   function Make (N : Integer) return Vec is (1 .. N => N);
   function Make (N : Integer) return Rec is (N, Red);

   R : Rec;
   V : Vec (3 .. 5) := (30, 40, 50);
   L : constant Light := (others => True);
   M : Matrix (1 .. 2, Red .. Amber) := ((1, 2), (3, 4));
   M2 : Matrix (2 .. 2, Amber .. Green) := (2 => (5, 6));
   M3 : Matrix (1 .. 2, Green .. Red);
   X : Variant;
   Y : Variant (Green, 1);
   N : Nothing;
   E : Vec (1 .. 0);
   S : String := "say ""a""";
   Z : Recs (1 .. 2);
   W : constant Vecs := (1 => (7, 8), 2 => (9, 10));
   NR : New_Rec := (1, Amber);
   NV : New_Vec := (5, 6);

   package Rec_Pairs is new Pairs (Rec);
   package Int_Pairs is new Pairs (Integer);
   package Name_Pairs is new Pairs (Point);
   use type Rec_Pairs.Pair, Int_Pairs.Pair, Name_Pairs.Pair;

   P : Point := Make (4, 5);
   C : constant Shape := Circle (8);
   Q : Shape;
   H : Handle;
   T : Table;
   I : Integer := 2;
begin
   Put_Line (R'Image);
   Put_Line (Rec'Image (R));
   Put_Line (Rec'Image ((7, Red)));
   Put_Line (V'Image);
   Put_Line (L'Image);
   Put_Line (M'Image);
   Put_Line (M2'Image);
   Put_Line (M3'Image);
   Put_Line (X'Image);
   Put_Line (Y'Image);
   Put_Line (N'Image);
   Put_Line (E'Image);
   Put_Line (S'Image);
   Put_Line (String'("a" & ASCII.LF)'Image);
   Put_Line (String'("")'Image);
   Put_Line (Word'('b', 'a')'Image & Word'('b', None)'Image);
   Put_Line (Z'Image);
   Put_Line (W'Image);
   Put_Line (Digit_List'(1, 2, 3)'Image);
   Put_Line (NR'Image & NV'Image);
   --  Other prefixes
   Put_Line (Vec'(Make (2))'Image);
   Put_Line (Rec'(Make (2))'Image);
   Put_Line (Z (2)'Image & Z (I).B'Image & W (I)'Image);
   Put_Line (V (3 .. 4)'Image);
   --  Private types
   Put_Line (P'Image);
   Put_Line (C'Image);
   Put_Line (Q'Image);
   Put_Line (H'Image);
   Put_Line (T'Image);
   Put_Line (Circle (I)'Image);
   Put_Line (Rec_Pairs.Text (R + (4, Red)));
   Put_Line (Int_Pairs.Text (1 + 2));
   Put_Line (Name_Pairs.Pair'Image (P + P));
   Put_Line (List'Image ((null, 2.5)));
   declare
      W : constant Wide_Wide_String := R'Wide_Wide_Image;
   begin
      Put_Line (W'Length'Image & R'Wide_Image'Length'Image);
   end;
end Composites;
