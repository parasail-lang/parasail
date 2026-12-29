--  Enumeration literals of the private part as actual parameters of instances
with Ada.Text_IO; use Ada.Text_IO;
with Colors;
with Keeper;
procedure Literals is
   generic
   package Outer is
      type Priv is private;
      function Get return Integer;
   private
      type Priv is (W, X, 'y');
      package K1 is new Keeper (Priv, X);
      package K2 is new Keeper (Priv, 'y');
      Deferred : constant Priv := X;
      function Get return Integer is
        (Priv'Pos (K1.Copy) + 10 * Priv'Pos (K2.Copy)
         + 100 * Priv'Pos (Deferred));
   end Outer;
   package Q1 is new Outer;

   package Local is
      type Priv is private;
      function Get return Integer;
   private
      type Priv is (W, X, 'y');
      package K1 is new Keeper (Priv, X);
      package K2 is new Keeper (Priv, 'y');
      function Get return Integer is
        (Priv'Pos (K1.Copy) + 10 * Priv'Pos (K2.Copy));
   end Local;
begin
   Put_Line (Colors.Code'Image & Q1.Get'Image & Local.Get'Image);
end Literals;
