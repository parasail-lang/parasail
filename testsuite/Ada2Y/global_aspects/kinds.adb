package body Kinds is

   procedure Draw (S : Shape) is
   begin
      Drawn := Drawn + S.Side;
   end Draw;

   overriding procedure Draw (S : Square) is
   begin
      Drawn := Drawn + S.Side * S.Side;
   end Draw;

   procedure Draw_All (S : Shape'Class) is
   begin
      Draw (S);
   end Draw_All;

   function Twice (X : Item) return Item is
   begin
      return X + X;
   end Twice;

end Kinds;
