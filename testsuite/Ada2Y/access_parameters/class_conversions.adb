--  Conversions to class-wide types as prefixes, also in a generic unit
with Ada.Text_IO; use Ada.Text_IO;
procedure Class_Conversions is
   package P is
      type R is tagged limited null record;
      procedure Reset (X : access R);
      procedure Clear (X : in out R);
   end P;
   package body P is
      procedure Reset (X : access R) is begin Put_Line ("reset"); end Reset;
      procedure Clear (X : in out R) is begin Put_Line ("clear"); end Clear;
   end P;
   generic
      type T is new P.R with private;
   procedure Use_It (X : access T);
   procedure Use_It (X : access T) is
   begin
      T'Class (X.all).Clear;
      P.R'Class (X.all).Reset;
      Reset (X); X.Reset;
      T'Class (X.all).Reset;
   end Use_It;
   procedure Use_D is new Use_It (P.R);
   V : aliased P.R;
begin
   P.R'Class (V).Reset;
   Use_D (V'Access);
end Class_Conversions;
