with Ada.Text_IO; use Ada.Text_IO;
procedure Interface_Classes is
   package P is
      type A is interface;
      function FA (X : A) return String is abstract;
      type B is interface;
      function FB (X : B) return String is abstract;
      type G is interface and A and B;
      function FG (X : G) return String is abstract;
      type R is tagged record I : Integer := 3; end record;
      function FR (X : R) return String is ("R" & Integer'Image (X.I));
      type C is new R and G with null record;
      overriding function FR (X : C) return String
        is ("CR" & Integer'Image (X.I));
      function FA (X : C) return String is ("CA");
      function FB (X : C) return String is ("CB");
      function FG (X : C) return String is ("CG");
      type D is new C with null record;
      overriding function FB (X : D) return String is ("DB");
      type Any_B is access all B'Class;
      type Any_R is access all R'Class;
   end P;
   use P;
   procedure SB (X : B'Class) is begin Put_Line (FB (X)); end SB;
   procedure SA (X : A'Class) is
   begin
      Put_Line (FA (X));
      if X in B'Class then SB (B'Class (X)); end if;
      if X in R'Class then Put_Line (FR (R'Class (X)));
      Put_Line (Integer'Image (R (R'Class (X)).I));
      end if;
   end SA;
   procedure SG (X : G'Class) is
   begin Put_Line (FG (X));
      SB (B'Class (X));
      SA (A'Class (X));
      SB (X);
      SA (X);
   end SG;
   CC : aliased C; DD : aliased D;
   PB : Any_B := DD'Access;
   PR : Any_R := new C;
begin
   SG (CC); SG (DD); SA (DD); SB (CC);
   Put_Line (PB.FB); PB := CC'Access; Put_Line (PB.FB);
   PB := Any_B (PR); Put_Line (PB.FB);
end Interface_Classes;
