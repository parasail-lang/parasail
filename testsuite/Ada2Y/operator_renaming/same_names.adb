--  The renamings have the names of the operators
with Ada.Text_IO; use Ada.Text_IO;
procedure Same_Names is
   package P is
      type T is new Integer;
      type D is new T;
      type U is range -100 .. 100;
      type Priv is private;
      function Make (X : Integer) return Priv;
   private
      type Priv is new Integer;
      function Make (X : Integer) return Priv is (Priv (X));
   end P;
   package Q is
      function "+" (L, R : P.T) return P.T renames P."+";
      function "-" (L, R : P.T) return P.T renames P."-";
      function "-" (R : P.T) return P.T renames P."-";
      function "<" (L, R : P.D) return Boolean renames P."<";
      function "*" (L, R : P.D) return P.D renames P."*";
      function "=" (L, R : P.Priv) return Boolean renames P."=";
      function ">=" (L, R : P.U) return Boolean renames P.">=";
   end Q;
   generic
      type T is private;
      with function "+" (L, R : T) return T is <>;
      with function ">" (L, R : T) return Boolean is <>;
   function G (L, R : T) return T;
   function G (L, R : T) return T is (if L > R then L + R else R);
   procedure Inner is
      use Q;
      A : P.T := 5; B : P.T := 2; C : P.D := 6; D : P.D := 7; U : P.U := 1;
   begin
      Put_Line (P.T'Image (A + B) & P.T'Image (A - B) & P.T'Image (-A));
      Put_Line (Boolean'Image (C < D) & P.D'Image (C * D));
      Put_Line (Boolean'Image (P.Make (1) = P.Make (1)) & Boolean'Image (P.Make (1) /= P.Make (1)));
      Put_Line (Boolean'Image (U >= 2));
   end Inner;
   procedure Local is
      function "+" (L, R : P.T) return P.T renames P."+";
      function ">" (L, R : P.T) return Boolean renames P.">";
      function H is new G (P.T);
      function Std (L, R : Integer) return Integer renames "+";
      function Std2 (L, R : Integer) return Integer renames Standard."*";
      function "&" (L, R : String) return String renames Standard."&";
   begin
      Put_Line (P.T'Image (H (5, 4)) & P.T'Image (H (3, 4)) & Integer'Image (Std (1, 2)) & Integer'Image (Std2 (3, 2)) & "x");
   end Local;
begin
   Inner;
   Local;
end Same_Names;
