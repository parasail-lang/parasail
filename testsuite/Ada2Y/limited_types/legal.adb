--  Types that seem to be limited, but are not, or only elsewhere (RM 7.5),
--  and values of limited types that are not copies
with Ada.Text_IO; use Ada.Text_IO;
procedure Legal is
   type Lim is limited record
      N : Integer := 1;
   end record;
   function "=" (X, Y : Lim) return Boolean is (X.N = Y.N);
   type Ptr is access Lim;
   type Rec is record
      P : Ptr;
   end record;
   type Ptrs is array (1 .. 2) of Ptr;

   type Shape is limited interface;
   type Square is new Shape with record   --  not limited (7.5 (6/2))
      Side : Integer := 1;
   end record;

   package P is
      type Priv is limited private;
      procedure Copy (X : out Priv; Y : Priv);
      type Holder is limited private;
      procedure Copy (X : out Holder; Y : Holder);
      procedure Set (X : in out Holder; N : Integer);
      function Get (X : Holder) return Integer;
   private
      type Priv is record
         N : Integer := 5;
      end record;
      type Holder is record
         C : Priv;
      end record;
   end P;
   package body P is
      procedure Copy (X : out Priv; Y : Priv) is
      begin
         X := Y;
      end Copy;
      procedure Copy (X : out Holder; Y : Holder) is
         Z : constant Holder := Y;
      begin
         X := Z;
      end Copy;
      procedure Set (X : in out Holder; N : Integer) is
      begin
         X.C.N := N;
      end Set;
      function Get (X : Holder) return Integer is (X.C.N);
   end P;

   generic
      type Item is private;
   procedure Swap (X, Y : in out Item);
   procedure Swap (X, Y : in out Item) is
      Z : constant Item := X;
   begin
      X := Y;
      Y := Z;
   end Swap;
   procedure Swap_Squares is new Swap (Square);

   function Made (N : Integer) return Lim is
   begin
      return X : Lim do
         X.N := N;
      end return;
   end Made;

   type Root is abstract tagged limited null record;
   type Child is new Root with record
      N : Integer := 8;
   end record;
   function Any (N : Integer) return Root'Class is
   begin
      return X : Child do   --  not the type of the result
         X.N := N;
      end return;
   end Any;

   L1, L2 : Lim;
   L3     : Lim := Made (7);
   L4     : Lim renames L1;
   L5     : constant Lim := (N => 1);
   R1, R2 : Rec;
   A, B   : Ptrs;
   S1, S2 : Square;
   H1, H2 : P.Holder;
begin
   S2.Side := 2;
   Swap_Squares (S1, S2);
   R1.P := new Lim;
   R2 := R1;
   A := B;
   P.Set (H2, 3);
   P.Copy (H1, H2);
   Put_Line (Boolean'Image (L1 = L2) & Boolean'Image (L4 = L5)
             & Boolean'Image (L3 = L1));
   Put_Line (Boolean'Image (R1 = R2) & Boolean'Image (A = B)
             & Boolean'Image (S1 = S2));
   Put_Line (S1.Side'Image & L3.N'Image & P.Get (H1)'Image
             & Child (Any (9)).N'Image);
end Legal;
