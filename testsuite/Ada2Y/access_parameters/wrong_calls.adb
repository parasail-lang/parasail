--  Calls that do not match
procedure Wrong_Calls is
   package P is
      type R is tagged limited null record;
      procedure Set (X : access R; To : Integer);
      procedure Obj (X : in out R; To : Integer);
   end P;
   package body P is
      procedure Set (X : access R; To : Integer) is null;
      procedure Obj (X : in out R; To : Integer) is null;
   end P;
   package Q is type D is new P.R with null record; end Q;
   type Other is tagged null record;
   W : aliased Q.D; Z : aliased Other; V : aliased P.R;
begin
   P.Obj (W, 1);            --  ERROR
   P.Set (W'Access, 1);     --  ERROR
   P.Set (Z'Access, 1);     --  ERROR
   P.Set (V'Access, 1.5);   --  ERROR
   V.Set (1, 2);            --  ERROR
end Wrong_Calls;
