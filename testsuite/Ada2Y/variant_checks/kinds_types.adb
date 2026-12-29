package body Kinds_Types is
   procedure Area (S : in out Shape) is begin S.Radius := S.Radius * 2;
      end Area;
   procedure Text_Of (S : Shape; T : out String) is begin T := "abc";
      T (1) := (if S.Radius > 0 then '+' else '-'); end Text_Of;
   package body Priv is
      procedure Check (N : out Integer) is V : T; begin V.Y := V.Y + 1;
         N := V.Y; V := (B => True, X => 9); N := N + V.X; end Check;
      procedure Check_Bad (N : out Integer) is V : T; begin V.Y := V.Y + 1;
         N := V.Y; V := (B => True, X => 9); N := N + V.Y; end Check_Bad;
   end Priv;
end Kinds_Types;
