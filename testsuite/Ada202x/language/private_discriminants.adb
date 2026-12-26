--  Discriminants of private types

with Ada.Text_IO; use Ada.Text_IO;
with Ada.Strings.Unbounded;
procedure Private_Discriminants is
   package P is
      type T (N : Positive) is private;
      type M (B : Boolean := False) is limited private;
      function Make (S : String) return T;
      function Img (X : T) return String;
      procedure Set (X : in out M; V : Integer);
      function Get (X : M) return Integer;
      type Acc is access T;
      type Tg (D : Integer) is tagged record
         X : Integer := D + 1;
      end record;
      type Tg2 is new Tg with record Y : Integer := 4; end record;
      type Tg3 is new Tg (5) with record Z : Integer := 6; end record;
      type Tg4 (E : Integer) is new Tg (E) with record W : Integer := E * 10; end record;
   private
      type T (N : Positive) is record
         S : String (1 .. N);
      end record;
      type M (B : Boolean := False) is record
         case B is
            when False => I : Integer := 1;
            when True => F : Float := 2.0;
         end case;
      end record;
   end P;
   package body P is
      function Make (S : String) return T is
      begin
         return (N => S'Length, S => S);
      end Make;
      function Img (X : T) return String is (X.N'Image & X.S);
      procedure Set (X : in out M; V : Integer) is
      begin
         if not X.B then X.I := V; end if;
      end Set;
      function Get (X : M) return Integer is
      begin
         if X.B then return Integer (X.F); else return X.I; end if;
      end Get;
   end P;
   use P;
   type D is new T;
   type D3 is new T (3);
   A : T := Make ("hello");
   A2 : T (2) := Make ("ab");
   M1 : M; M2 : M (True);
   Q : Acc := new T'(Make ("zz"));
   G : Tg (3); G2 : Tg2 (8); G3 : Tg3; G4 : Tg4 (2);
   DD : D := Make ("dee");
   E3 : D3;
   type Matrix is array (Integer range <>, Integer range <>) of Integer;
   type Sq (Size : Positive) is record
      Mat : Matrix (1 .. Size, 1 .. Size) := (others => (others => 1));
   end record;
   SQ1 : Sq (3);
   Sum : Integer := 0;
   subtype Idx is Integer range 2 .. 4;
   SI : String (Idx) := "abc";
   type Arr is array (1 .. 2) of T (2);
   AA : Arr := (others => Make ("pq"));
   package UB renames Ada.Strings.Unbounded;
begin
   Put_Line (Img (A) & Img (A2) & Img (Q.all) & Img (AA (2)));
   Set (M1, 5); Set (M2, 9);
   Put_Line (Get (M1)'Image & Get (M2)'Image & M2.B'Image & A.N'Image);
   Put_Line (G.X'Image & G2.D'Image & G2.X'Image & G2.Y'Image & G3.D'Image & G3.X'Image & G3.Z'Image & G4.E'Image & G4.X'Image & G4.W'Image);
   Put_Line (Img (DD) & E3.N'Image);
   for R in SQ1.Mat'Range (1) loop
      for C in SQ1.Mat'Range (2) loop
         Sum := Sum + SQ1.Mat (R, C);
      end loop;
   end loop;
   Put_Line (Sum'Image & SQ1.Mat'Last (2)'Image);
   Put_Line (SI & SI'First'Image);
   begin
      A := Make ("long string");
      Put_Line ("none");
   exception when Constraint_Error => Put_Line ("CE a");
   end;
   A := Make ("LLOEH");
   Put_Line (Img (A));
   begin
      AA (1) := Make ("xyz");
      Put_Line ("none");
   exception when Constraint_Error => Put_Line ("CE b");
   end;
   begin
      Q.all := Make ("xyz");
      Put_Line ("none");
   exception when Constraint_Error => Put_Line ("CE c");
   end;
   Q := new T (7);
   Put_Line (Q.N'Image);
   Put_Line (A'Constrained'Image & M1'Constrained'Image & M2'Constrained'Image);
end Private_Discriminants;
