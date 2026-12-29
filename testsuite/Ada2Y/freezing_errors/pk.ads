--  Uses that do not freeze a private type or deferred constant
with Generics; use Generics;
package Pk is
   type Priv is private;
   DC : constant Priv;
   Size : constant Integer;

   subtype Sp is Priv;
   type R is record C : Sp := DC; N : Integer := Size; end record;
   type A is array (1 .. 2) of R;
   function Next (P : Priv := DC; N : Integer := Size) return Priv;
   type Disc (D : Integer) is private;
   type Ref is access Disc;
   subtype Two is Disc (2);
   subtype Ref_3 is Ref (3);
   function Make return Two;
   procedure Set (X : in out Priv);
   function Pos (X : Priv := DC) return Integer;

   package Iterators is new Of_Incomplete (Priv);
   package Numbers is new Of_Type (Integer);

   package Inner is
      type R2 is record C : Priv; end record;
      function F return Priv;
   end Inner;

   generic
      Inp : Priv := DC;
      N : Integer := Size;
   package G is
      function Both return Integer;
   end G;
private
   type Disc (D : Integer) is record C : Priv; end record;
   function Hidden (P : Priv) return Integer;
   type Priv is (Aa, Bb, Cc);
   Early : Priv := Aa;
   DC : constant Priv := Bb;
   Size : constant Integer := 5;
   Late : Priv := DC;
   Total : constant Integer := Size + 1;
   Whole : A;
   package I is new Of_Value (Priv, DC);
end Pk;
