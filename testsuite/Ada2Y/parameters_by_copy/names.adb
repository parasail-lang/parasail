with Ada.Text_IO; use Ada.Text_IO;
procedure Names is
   type Arr is array (1 .. 3) of Integer;
   type Rec is record
      C : Integer := 1;
      A : Arr := (1, 2, 3);
   end record;
   type Fn is access function (X : Integer) return Integer;
   function Inc (X : Integer) return Integer is (X + 1);
   function Dec (X : Integer) return Integer is (X - 1);
   type Proc is access procedure (X : in out Integer);
   Failure : exception;

   package Priv is
      type T is private;
      procedure Set (X : in out T; V : Integer; Fail : Boolean);
      function Value (X : T) return Integer;
   private
      type T is new Integer;
   end Priv;
   package body Priv is
      procedure Set (X : in out T; V : Integer; Fail : Boolean) is
      begin
         X := T (V);
         if Fail then
            raise Failure;
         end if;
      end Set;
      function Value (X : T) return Integer is (Integer (X));
   end Priv;

   generic
      type G is private;
   procedure Gen (X : in out G; V : G);
   procedure Gen (X : in out G; V : G) is
   begin
      X := V;
      raise Failure;
   end Gen;
   procedure Gen_Int is new Gen (Integer);

   R : Rec;
   A : Arr := (1, 2, 3);
   V : aliased Integer := 1;
   F : Fn := Inc'Access;
   P : Priv.T;

   procedure Rep_R (X : in out Integer) is
      Junk : Rec;
   begin
      X := 7;
      R := (C => 50, A => (4, 5, 6));
      Junk := R;
      X := X + 1;
      Put_Line ("in Rep_R" & R.C'Image & X'Image);
   end Rep_R;
   procedure Rep_A (X : in out Integer) is
   begin
      A := (10, 20, 30);
      X := X + 1;
      Put_Line ("in Rep_A" & A (2)'Image & X'Image);
   end Rep_A;
   procedure Rep_Comp (X : in out Integer) is
   begin
      R.A := (10, 20, 30);
      X := X + 1;
   end Rep_Comp;
   procedure Al (X : aliased in out Integer) is
   begin
      X := 77;
      Put_Line ("aliased" & V'Image);
   end Al;
   procedure Sub (X : in out Fn) is
   begin
      X := Dec'Access;
      Put_Line ("F" & F (10)'Image);
   end Sub;
   procedure Fail (X : in out Integer) is
   begin
      X := 99;
      raise Failure;
   end Fail;
   procedure Rec_Call (X : in out Integer; N : Natural) is
   begin
      if N > 0 then
         X := X + 1;
         Rec_Call (X, N - 1);
      end if;
   end Rec_Call;
   procedure No_Set (X : out Integer) is null;
   function Two (X : in out Integer; Y : out Integer) return Integer is
   begin
      X := X * 2;
      Y := X + 1;
      return X + Y;
   end Two;
   Q : constant Proc := Fail'Access;
   W : Integer renames A (2);
   Z : Integer;
begin
   Rep_R (R.C);  Put_Line (R.C'Image & R.A (1)'Image);
   Rep_A (A (2));  Put_Line (A (1)'Image & A (2)'Image & A (3)'Image);
   Rep_Comp (R.A (3));  Put_Line (R.A (1)'Image & R.A (3)'Image);
   Al (V);
   Sub (F);  Put_Line ("F" & F (10)'Image);
   Priv.Set (P, 3, False);
   begin
      Priv.Set (P, 4, True);
   exception
      when Failure => Put_Line ("private" & Priv.Value (P)'Image);
   end;
   begin
      V := 5;
      Gen_Int (V, 6);
   exception
      when Failure => Put_Line ("generic" & V'Image);
   end;
   begin
      Q (V);
   exception
      when Failure => Put_Line ("access" & V'Image);
   end;
   begin
      Fail (W);
   exception
      when Failure => Put_Line ("renamed" & W'Image);
   end;
   Rec_Call (V, 5);  Put_Line ("recursive" & V'Image);
   V := 3;
   Put_Line (Integer'Image (Two (V, Z) * 2) & V'Image & Z'Image);
   No_Set (Z);
   Z := 1;
end Names;
