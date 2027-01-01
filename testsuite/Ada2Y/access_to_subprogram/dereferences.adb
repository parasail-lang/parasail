--  F.all as the name of a subprogram: in renamings (RM 8.5.4) and as an
--  actual parameter of instances (RM 12.6)

with Ada.Text_IO; use Ada.Text_IO;

procedure Dereferences is

   type Func is access function (X : Integer) return Integer;
   type Proc is access procedure (X : in out Integer);
   type Binary is access function (Left, Right : Integer) return Integer;
   type Simple is access procedure;

   function Twice (X : Integer) return Integer is (2 * X);
   function Thrice (X : Integer) return Integer is (3 * X);
   function Product (Left, Right : Integer) return Integer is (Left * Right);

   procedure Increment (X : in out Integer) is
   begin
      X := X + 1;
   end Increment;

   procedure Hello is
   begin
      Put_Line ("Hello");
   end Hello;

   F : Func := Twice'Access;
   P : Proc := Increment'Access;
   B : Binary := Product'Access;
   S : Simple := Hello'Access;
   I : Integer := 1;

   type Table is array (1 .. 3) of Func;
   T : Table := (Twice'Access, Thrice'Access, null);

   type Rec is record
      C : Func := Thrice'Access;
   end record;
   R : Rec;

   --  Renamings keep the subprogram that is designated here
   function From_Object (X : Integer) return Integer renames F.all;
   function From_Array (Y : Integer) return Integer renames T (2).all;
   function From_Record (Z : Integer := 7) return Integer renames R.C.all;
   procedure Next (N : in out Integer) renames P.all;
   procedure Greet renames S.all;
   function "&" (Left, Right : Integer) return Integer renames B.all;
   function "&" (Left : Integer; Right : Boolean) return Integer is
     (if Right then Left else 0);

   generic
      with function G (X : Integer) return Integer;
   function Apply (X : Integer) return Integer;

   function Apply (X : Integer) return Integer is (G (X) + 1);

   generic
      type T is private;
      with procedure G (X : in out T);
   package Do_Twice is
      procedure Run (X : in out T);
   end Do_Twice;

   package body Do_Twice is
      procedure Run (X : in out T) is
      begin
         G (X);
         G (X);
      end Run;
   end Do_Twice;

   generic
      with function "+" (L, R : Integer) return Integer;
   function Combine (L, R : Integer) return Integer;

   function Combine (L, R : Integer) return Integer is (L + R);

   function Of_Object is new Apply (F.all);
   function Of_Array is new Apply (G => T (1).all);
   package Twice_Next is new Do_Twice (Integer, P.all);
   function Of_Operator is new Combine (B.all);

   package Pack is
      function Later (X : Integer) return Integer;
      --  Completed by a renaming
   end Pack;

   package body Pack is
      function Later (X : Integer) return Integer renames F.all;
   end Pack;

   procedure With_Parameter
     (H : not null access function (X : Integer) return Integer)
   is
      function Local (X : Integer) return Integer renames H.all;
      function Plus_One is new Apply (H.all);
   begin
      Put_Line (Local (4)'Image & Plus_One (4)'Image);
   end With_Parameter;

   procedure Null_Renaming is
      N : Func;
      function Bad (X : Integer) return Integer renames N.all;
   begin
      Put_Line ("no exception");
   end Null_Renaming;

   procedure Null_Actual is
      N : Func;
      function Bad is new Apply (N.all);
   begin
      Put_Line ("no exception");
   end Null_Actual;
begin
   F := Thrice'Access;
   T := (others => null);
   R.C := null;
   P := null;
   S := null;
   B := null;

   Put_Line (From_Object (5)'Image & From_Array (5)'Image
             & From_Record (Z => 5)'Image & From_Record'Image);
   Next (I);
   Next (N => I);
   Put_Line (I'Image);
   Greet;
   Put_Line (Integer'Image (3 & 5) & Integer'Image (3 & True));

   Put_Line (Of_Object (5)'Image & Of_Array (6)'Image
             & Of_Operator (6, 7)'Image);
   Twice_Next.Run (I);
   Put_Line (I'Image);
   Put_Line (Pack.Later (5)'Image);

   With_Parameter (F);
   With_Parameter (Twice'Access);

   begin
      Null_Renaming;
   exception
      when Constraint_Error => Put_Line ("Constraint_Error for a renaming");
   end;
   begin
      Null_Actual;
   exception
      when Constraint_Error => Put_Line ("Constraint_Error for an actual");
   end;
end Dereferences;
