--  Quantified expressions of types derived from Boolean, RM 4.5.8 (5/3).  GNAT
--  rejects them.
with Ada.Text_IO; use Ada.Text_IO;
with Ada.Containers.Vectors;
procedure Derived is
   type Switch is new Boolean;
   subtype Known is Switch;
   package V is new Ada.Containers.Vectors (Positive, Switch);
   type Arr is array (Positive range <>) of Switch;
   type Mat is array (1 .. 2, 1 .. 2) of Known;
   A : constant Arr := (True, False, True);
   X : constant V.Vector := [True, False];
   M : constant Mat := ((True, True), (True, True));
   procedure Put (S : Switch) is
   begin
      Put_Line ("switch " & S'Image);
   end Put;
   procedure Put (S : Boolean) is
   begin
      Put_Line ("boolean " & S'Image);
   end Put;
   function Id (S : Switch) return Switch is (S);
   function Any (Y : V.Vector) return Switch is (for some S of Y => S);
   generic type T is new Boolean; Y : T; package G is
      Z : constant T := (for all I in 1 .. 3 => Y);
   end G;
   package I is new G (Switch, True);
begin
   Put (for all S of A => S); Put (for some S of X => S);
   Put (for all S of M => S);
   Put (for all I in A'Range => A (I) or not A (I));
   Put (for some S of A => S and then not S);
   Put (for all S of X => (for some T of A => S = T));
   Put (for all S of X => (for some T of A => S and T));
   Put (for some S of A => (for all T of X when T => Id (T) and S));
   Put (Any (X));
   Put (I.Z);
   Put (not (for some C in X.Iterate => X (C)));
   Put ((for all S of X => S) xor (for some S of A => S));
   if (for some S of X => S) and then (for all S of A => S) then Put_Line ("bad"); end if;
   Put (for all S of X => Boolean (S));
end Derived;
