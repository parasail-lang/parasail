with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
with Ada.Containers.Vectors;
with Ada.Containers.Indefinite_Ordered_Maps;
--  Iterated components with an iterator; the same output as with GNAT
procedure Iterators is
   Live, Total : Integer := 0;
   package P is
      type C is new Ada.Finalization.Controlled with record N : Integer := 0; end record;
      overriding procedure Initialize (X : in out C);
      overriding procedure Adjust (X : in out C);
      overriding procedure Finalize (X : in out C);
      function Make (N : Integer) return C;
      type Lim is limited record N : Integer; end record;
      function Make_Lim (N : Integer) return Lim is ((N => N));
   end P;
   package body P is
      procedure Initialize (X : in out C) is begin Live := Live + 1; Total := Total + 1; end;
      procedure Adjust (X : in out C) is begin Live := Live + 1; Total := Total + 1; end;
      procedure Finalize (X : in out C) is begin Live := Live - 1; end;
      function Make (N : Integer) return C is begin return R : C do R.N := N; end return; end Make;
   end P;
   type Cs is array (Positive range <>) of P.C;
   type Lims is array (Positive range <>) of P.Lim;
   type Ptr is not null access constant Integer;
   type Ptrs is array (Positive range <>) of Ptr;
   type Vec is array (Positive range <>) of Integer;
   type Mat is array (Positive range <>, Character range <>) of Integer;
   type Vecs is array (Positive range <>) of Vec (1 .. 2);
   type Bits is array (Character range <>) of Boolean;
   package Maps is new Ada.Containers.Indefinite_Ordered_Maps (String, Integer);
   package Vectors is new Ada.Containers.Vectors (Natural, Integer);
   T : constant Vec := (3, 1, 4, 1, 5);
   M : constant Mat (1 .. 2, 'a' .. 'c') := ((1, 2, 3), (4, 5, 6));
   Mp : Maps.Map; Hello : constant String := "Hello";
   V : Vectors.Vector;
   function Image (X : Integer) return String is (X'Image);
   function F (N : Integer) return Vec is ([for I in 1 .. N => I * I]);
   procedure Show (V : Vec) is
   begin
      Put (V'Length'Image & ":");
      for X of V loop Put (X'Image); end loop;
      New_Line;
   end Show;
   function Sum (V : Vec) return Integer is
      R : Integer := 0;
   begin
      for X of V loop R := R + X; end loop;
      return R;
   end Sum;
begin
   declare
      Q : constant Ptrs := [for X of T when X > 3 => new Integer'(X)];
   begin
      Put_Line (Q (1).all'Image & Q'Length'Image);
   end;
   Mp.Include ("one", 1); Mp.Include ("two", 2);
   for I in 1 .. 4 loop V.Append (I); end loop;
   Show ([for X of Mp => X]);
   Show ([for C in Mp.Iterate => Maps.Key (C)'Length + Maps.Element (C)]);
   Show ([for X of V when X mod 2 = 0 => X]);
   Show ([for X of F (4) => X + 1]);
   Show ([for X of F (4) when X > 1 => Sum ([for Y of T when Y < X => Y])]);
   Show ([for X of T (2 .. 3) => X]);
   Show ([for X : Integer of T => X]);
   Show ([for X of Vec'(7, 8) => X]);
   declare
      Vs : constant Vecs := [for X of T when X > 3 => [X, X + 1]];
      Ws : constant Vecs := [for X of T when X > 3 => (1 => X, 2 => 0)];
      S : constant String := [for C of Hello when C /= 'l' => C];
      B : constant Bits ('x' .. 'z') := [for X of Vec'(1, 2, 3) => X = 2];
      N : Integer := 0;
   begin
      Show (Vs (2)); Show (Ws (1)); Put_Line (S & B ('y')'Image);
      N := Sum ([for X of T => X]) + Sum (Vec'[for X of V => X]);
      Put_Line (N'Image);
   end;
   for X of Vec'[for Y of T => Y + 1] loop Put (X'Image); end loop;
   New_Line;
   declare
      X : Vec (1 .. 3);
   begin
      X := [for Y of T => Y];
      Put_Line ("no exception");
   exception
      when Constraint_Error => Put_Line ("CE");
   end;
   Show ([for X of M => X]);
end Iterators;
