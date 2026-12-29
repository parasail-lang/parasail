--  Many uses of private types outside their packages that are correct
with Ada.Text_IO; use Ada.Text_IO;
procedure Uses is
   package Nums is
      type Money is private;
      type Handle is limited private;
      type Buffer (Max : Positive) is private;
      type Color is private;
      Zero : constant Money;
      Red, Green : constant Color;
      function Of_Cents (N : Integer) return Money;
      function "+" (L, R : Money) return Money;
      function "<" (L, R : Money) return Boolean;
      function Image (M : Money) return String;
      procedure Open (H : in out Handle);
      function Is_Open (H : Handle) return Boolean;
      procedure Add (B : in out Buffer; C : Character);
      function Text (B : Buffer) return String;
      generic
         type Item is private;
         with function Img (X : Item) return String;
      package Boxes is
         type Box is private;
         function Wrap (X : Item) return Box;
         function Show (B : Box; M : Money := Zero) return String;
      private
         type Box is record X : Item; end record;
      end Boxes;
      package Inner is
         type Rate is private;
         Unit : constant Rate;
         function Apply (M : Money; R : Rate) return Money;
         function "*" (M : Money; R : Rate) return Money renames Apply;
      private
         type Rate is range 0 .. 100;
         Unit : constant Rate := 7;
      end Inner;
   private
      type Money is new Integer;
      type Handle is new Boolean;
      type Buffer (Max : Positive) is record
         Len : Natural := 0;
         S : String (1 .. Max);
      end record;
      type Color is (R, G, B);
      Zero : constant Money := 0;
      Red : constant Color := R;
      Green : constant Color := Color'Succ (R);
   end Nums;
   package body Nums is
      function Of_Cents (N : Integer) return Money is (Money (N));
      function "+" (L, R : Money) return Money is (Money (Integer (L) + Integer (R)));
      function "<" (L, R : Money) return Boolean is (Integer (L) < Integer (R));
      function Image (M : Money) return String is (Integer (M)'Image);
      procedure Open (H : in out Handle) is begin H := True; end Open;
      function Is_Open (H : Handle) return Boolean is (Boolean (H));
      procedure Add (B : in out Buffer; C : Character) is
      begin B.Len := B.Len + 1; B.S (B.Len) := C; end Add;
      function Text (B : Buffer) return String is (B.S (1 .. B.Len));
      package body Boxes is
         function Wrap (X : Item) return Box is (X => X);
         function Show (B : Box; M : Money := Zero) return String is
            (Img (B.X) & Integer'Image (Integer (M * 2)));
      end Boxes;
      package body Inner is
         function Apply (M : Money; R : Rate) return Money is (M * Money (R));
      end Inner;
   end Nums;
   use Nums;
   use type Nums.Inner.Rate;
   generic
      type T is private;
      with function "+" (L, R : T) return T is <>;
      with function Less (L, R : T) return Boolean;
   function Sum_If (A, B : T) return T;
   function Sum_If (A, B : T) return T is (if Less (A, B) then "+" (A, B) else A);
   function S is new Sum_If (Money, Less => "<");
   type Pair is record A, B : Money; H : Handle; end record;
   type Vec is array (1 .. 3) of Money;
   type Ref is access Money;
   type Cash is new Money;
   function Img (C : Cash) return String renames Image;
   package MB is new Nums.Boxes (Money, Image);
   M : Money := Of_Cents (5);
   P : Pair := (A => M, B => Zero, H => <>);
   V : Vec := (others => M);
   R : Ref := new Money'(M);
   C : Cash := Cash (M);
   D : Cash := C + C;
   Buf : Buffer (10);
   B2 : Buffer (10) := Buf;
   Q : Pair;
begin
   Put_Line (Image (S (M, M + M)) & Image (S (M + M, M)));
   Open (P.H);
   Put_Line (Is_Open (P.H)'Image & Boolean'Image (M in Money) & Boolean'Image (V (1) = P.A)
     & Boolean'Image (Money (C) = M) & Boolean'Image (D = C) & Boolean'Image (V = (1 .. 3 => M)));
   R.all := R.all + M;
   Put_Line (Image (R.all) & Img (D) & Image (Money (D)));
   Add (Buf, 'x'); Add (Buf, 'y');
   Put_Line (Text (Buf) & Buf.Max'Image & Boolean'Image (Buf = B2) & Boolean'Image (Red /= Green));
   B2 := Buf;
   Put_Line (Text (B2) & Image (Inner.Apply (M, Inner.Unit)));
   Put_Line (MB.Show (MB.Wrap (M)));
   for X of V loop Put (Image (X)); end loop;
   New_Line;
   if M < R.all and then not (Zero < Zero) then Put_Line ("less"); end if;
end Uses;
