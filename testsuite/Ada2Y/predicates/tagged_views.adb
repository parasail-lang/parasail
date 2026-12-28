with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Tagged_Views is
   --  Predicates and view conversions of tagged types
   package P is
      type R is tagged record N : Integer := 1; end record
        with Dynamic_Predicate => R.N /= 13;
      procedure Inc (X : in out R);
      procedure Look (X : R);
      type D is new R with record M : Integer := 0; end record;
      procedure Inc (X : in out D);
   end P;
   package body P is
      procedure Inc (X : in out R) is begin X.N := X.N + 1; end Inc;
      procedure Inc (X : in out D) is begin R (X).Inc; X.M := 5; end Inc;
      procedure Look (X : R) is begin Put_Line (X.N'Image); end Look;
   end P;
   use P;
   X : D;
begin
   Inc (R (X));      Put_Line (X.N'Image & X.M'Image);
   R (X).Inc;        Put_Line (X.N'Image & X.M'Image);
   Inc (X);          Put_Line (X.N'Image & X.M'Image);
   R (X) := (N => 8);  Put_Line (X.N'Image & X.M'Image);
   Look (R (X));
   R (X).N := 12;
   begin
      Inc (R (X)); Put_Line ("wrong");
   exception when Assertion_Error => Put_Line ("raised" & X.N'Image);
   end;
end Tagged_Views;
