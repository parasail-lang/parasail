--  Uses of private types and deferred constants that freeze them before their
--  full declarations.  Each line marked with ERROR has one.
with Generics; use Generics;
package Early is
   type Priv is private;
   type Tag is tagged private;
   DC : constant Priv;
   Size : constant Integer;

   subtype Sp is Priv;
   type R is record C : Sp; end record;
   type A is array (1 .. 2) of R;
   type T2 is tagged record C : Priv; end record;

   V1 : Priv;                                    --  ERROR
   V2 : Sp;                                      --  ERROR
   V3 : R;                                       --  ERROR
   V4 : A;                                       --  ERROR
   V5 : array (1 .. 2) of Priv;                  --  ERROR
   V6 : Integer := Size;                         --  ERROR
   V7 : constant Integer := 2 * (Size + 1);      --  ERROR
   V8 : Tag;                                     --  ERROR
   type N1 is new Priv;                          --  ERROR
   type N2 is new A;                             --  ERROR
   type N3 is new T2 with null record;           --  ERROR
   type N4 is new Tag with null record;          --  ERROR
   package I1 is new Of_Type (Priv);             --  ERROR
   package I2 is new Of_Type (R);                --  ERROR
   package I3 is new Of_Value (Integer, Size);   --  ERROR

   package Inner is
      V : Priv;                                  --  ERROR
   end Inner;

   generic
      Inp : Priv := DC;
   package G is
      V : Priv;                                  --  ERROR
   end G;

   generic
      Inp : Integer := Size;
   package G2 is end G2;
   package I4 is new G2;                         --  ERROR
private
   package I5 is new Of_Type (Priv);             --  ERROR
   type Priv is (Aa, Bb);
   type Tag is tagged null record;
   V9 : Priv;
   Va : Priv := DC;                              --  ERROR
   package I6 is new Of_Value (Priv, DC);        --  ERROR
   DC : constant Priv := Bb;
   Vb : Priv := DC;
   package I7 is new Of_Value (Priv, DC);
   Size : constant Integer := 2;
end Early;
