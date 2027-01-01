--  The same for all kinds of names
with Ada.Text_IO; use Ada.Text_IO;
procedure Kinds_Of_Actuals is
   subtype Small is Integer range 1 .. 5;
   type M2 is array (Boolean, 1 .. 2) of Small;
   type AA is array (1 .. 2) of M2;
   type Rec is record A : M2 := (others => (others => 1)); end record;
   type Vec is array (Positive range <>) of Small;
   type Ptr is access Vec;
   type RP is access Rec;
   type Recs is array (1 .. 2) of Rec;
   RS : Recs;
   type Lim is record S : Small := 1; V : Vec (1 .. 2) := (1, 1); end record;
   type Lims is array (Positive range <>, Positive range <>) of Lim;
   L : Lims (1 .. 2, 1 .. 2);
   M : M2 := (others => (others => 1));
   N : AA := (others => M);
   R : Rec; P : Ptr := new Vec'(1, 2, 3); Q : RP := new Rec; U : Vec (1 .. 3) := (1, 2, 3);
   function Get return RP is (Q);
   procedure Set (X : in out Integer; V : Integer) is begin X := V; end Set;
   function F (X : in out Integer; V : Integer) return Boolean is begin X := V; return True; end F;
   procedure Try (K : Integer) is
      procedure Ren (X : in out Small) is Y : Small renames X; begin Set (Y, 9); end Ren;
      B : Boolean := True;
   begin
      case K is
         when 1 => Set (M (B, 2), 9); when 2 => B := F (M (B, 2), 9);
         when 3 => Set (N (1) (B, 2), 9); when 4 => B := F (N (2) (B, 2), 9);
         when 5 => Set (R.A (B, 2), 9); when 6 => B := F (R.A (B, 2), 9);
         when 7 => Set (P (2), 9); when 8 => B := F (P.all (2), 9);
         when 9 => Set (Get.A (B, 1), 9); when 10 => B := F (Get.all.A (B, 1), 9);
         when 11 => Set (U (2), 9); when 12 => B := F (U (3), 9);
         when 13 => Ren (U (3));
         when 14 => declare Y : Small renames M (B, 1); begin Set (Y, 9); end;
         when 15 => Set (X => M (B, 2), V => 9);
         when 16 => B := F (V => 9, X => N (2) (B, 2));
         when 17 => for E of U loop Set (E, 9); end loop;
         when 18 => Set (RS (2).A (B, 1), 9); when 19 => B := F (L (1, 2).S, 9); when 20 => B := F (L (1, 2).V (2), 9);
         when 21 => Set (L (2, 2).S, 9); when 22 => B := F (RS (1).A (B, 2), 9);
         when others => null;
      end case;
      Put_Line (K'Image & " bad");
   exception when Constraint_Error => Put_Line (K'Image & " raised" & M (True, 2)'Image & U (1)'Image);
   end Try;
begin
   for K in 1 .. 22 loop Try (K); end loop;
end Kinds_Of_Actuals;
