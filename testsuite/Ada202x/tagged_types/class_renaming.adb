with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Renaming is
   package P is
      type Drawable is interface;
      procedure Draw (D : Drawable) is abstract;
      type Named is interface;
      function Name (N : Named) return String is abstract;
      type Base is tagged record X : Integer := 1; end record;
      type Circle is new Base and Drawable and Named with
        record R : Integer := 2;
      end record;
      procedure Draw (D : Circle);
      function Name (N : Circle) return String is ("circle");
      type Plain is new Base with null record;
      procedure Show (D : Drawable'Class); procedure Any (B : Base'Class);
   end P;
   package body P is
      procedure Draw (D : Circle) is
      begin Put_Line ("draw" & Integer'Image (D.R));
      end Draw;
      procedure Show (D : Drawable'Class) is
      begin D.Draw;
         if D in Named'Class then declare N : Named'Class
           renames Named'Class (D);
         begin Put_Line (Name (N));
         end;
      end if;
      end Show;
      procedure Any (B : Base'Class) is
      begin
         if B in Drawable'Class then Show (Drawable'Class (B));
         else Put_Line ("not drawable" & Integer'Image (B.X));
         end if;
      end Any;
   end P;
   use P;
   C : Circle; L : Plain;
begin
   Show (C); Any (C); Any (L); Put_Line (Boolean'Image (C in Drawable'Class));
   begin Show (Drawable'Class (Base'Class (L)));
   exception when Constraint_Error => Put_Line ("CE");
   end;
end Class_Renaming;
