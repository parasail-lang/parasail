--  The same in a package within a subprogram; see also package Early
with Early;
with Generics; use Generics;
procedure Premature is
   package Pk is
      type Priv is private;
      DC : constant Priv;
      type R is record C : Priv; end record;
      V1 : Priv;                                    --  ERROR
      V2 : R;                                       --  ERROR
      type N1 is new Priv;                          --  ERROR
      package I1 is new Of_Type (R);                --  ERROR
      package I2 is new Of_Value (Priv, DC);        --  ERROR
   private
      type Priv is (Aa, Bb);
      V3 : Priv := DC;                              --  ERROR
      DC : constant Priv := Bb;
      V4 : Priv := DC;
   end Pk;
begin
   null;
end Premature;
