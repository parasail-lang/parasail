with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
with Ada.Strings.Unbounded; use Ada.Strings.Unbounded;
procedure Places is
   type Row is array (Positive range <>) of Integer;
   type Real is digits 10;
   type Reals is array (Positive range <>) of Real;
   package P is
      A : constant Row := (1, 2, 3);
      Total : constant Integer := A'Reduce ("+", 0);
      function Sum (R : Row) return Integer is (R'Reduce ("+", 0));
      procedure Q (R : Row; N : Integer := A'Reduce ("*", 1))
        with Pre => R'Reduce ("+", 0) > 5;
      type T is tagged record I : Integer := A'Reduce ("-", 10); end record;
      function "+" (L : T; R : Integer) return T is (I => L.I + R);
   end P;
   package body P is
      procedure Q (R : Row; N : Integer := A'Reduce ("*", 1)) is
      begin Put_Line (N'Image & R'Length'Image); end Q;
   end P;
   use P;
   package V is new Ada.Containers.Vectors (Positive, Real);
   W : V.Vector := [1.5, 2.5];
   function Longest (L, R : Unbounded_String) return Unbounded_String is
     (if Length (L) >= Length (R) then L else R);
   type Names is array (1 .. 3) of Unbounded_String;
   N : Names := (To_Unbounded_String ("ab"), To_Unbounded_String ("abcd"), To_Unbounded_String ("x"));
   X : T;
begin
   Put_Line (Total'Image & Sum ((4, 5))'Image);
   Q ((1, 2, 3));
   Put_Line (Integer'Image (X.I));
   X := A'Reduce ("+", X);
   Put_Line (Integer'Image (X.I));
   if A'Reduce ("+", 0) = 6 then Put_Line ("six"); end if;
   Put_Line (A'Reduce ("+", 0)'Image);
   Put_Line (W'Reduce ("+", 0.0)'Image);
   Put_Line (To_String (N'Reduce (Longest, Null_Unbounded_String)));
   Put_Line (Real'Image (Reals'(1.0, 2.0)'Reduce (Real'Max, 0.5)));
   Put_Line (Integer'Image ([for I in 1 .. 3 => [for J in 1 .. I => J]'Reduce ("+", 0)]'Reduce ("+", 0)));
   Put_Line (Boolean'Image (for all I in 1 .. 3 => A (1 .. I)'Reduce ("+", 0) < 7));
   declare
      S : constant Integer := (declare B : constant Integer := A'Reduce ("+", 1); begin B * B);
   begin Put_Line (S'Image); end;
   Q ((1, 2));
exception when others => Put_Line ("assertion");
end Places;
