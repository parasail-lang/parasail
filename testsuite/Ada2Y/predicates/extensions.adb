with Ada.Text_IO; use Ada.Text_IO;
procedure Extensions is
   --  Extensions of a type with a predicate
   package P is
      type R is tagged record N : Integer := 1; end record
        with Dynamic_Predicate => R.N /= 13;
      type R0 is tagged record N : Integer := 1; end record;
      package T is
         function Same (X : R0) return R0;
         function Same2 (X : R0) return R0;
      end T;
      type D is new R with record M : Integer := 0; end record;
      type D0 is new R0 with record M : Integer := 0; end record;
      type D2 is new R with record M : Integer := 0; K : Integer := 5;
      end record;
   end P;
   package body P is
      package body T is
         function Ok (X : R0) return Boolean is (X.N /= 13);
         function Same (X : R0) return R0 is (X);
         function Same2 (X : R0) return R0 is
         begin
            if Ok (X) then return X; else raise Program_Error; end if;
         end Same2;
      end T;
   end P;
   use P;
   X : D;
   A : D := (N => 3, M => 4);
   B : D := (R with M => 4);
   Z : R;
   C : D := (Z with M => 4);
   E : D := (R'(N => 7) with M => 4);
   G : D0 := (T.Same (R0'(N => 7)) with M => 4);
   H : D0 := (T.Same2 (R0'(N => 7)) with M => 4);
   K : D2;
begin
   Put_Line (X.N'Image & X.M'Image);
   Put_Line (A.N'Image & A.M'Image);
   Put_Line (B.N'Image & B.M'Image);
   Put_Line (C.N'Image & C.M'Image);
   Put_Line (E.N'Image & E.M'Image);
   Put_Line (G.N'Image & G.M'Image);
   Put_Line (H.N'Image & H.M'Image);
   Put_Line (K.N'Image & K.M'Image & K.K'Image);
end Extensions;
