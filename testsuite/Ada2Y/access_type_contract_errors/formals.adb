--  Mistakes in the contracts of formal subprograms, which are reported
--  without an instance of the generic unit
procedure Formals is
   generic
      type T is private;
      with function Good (X : T) return Integer
        with Pre => X = X, Post => Good'Result > 0;
      with procedure Kind (X : T) with Pre => X;
      with procedure Old_In_Pre (N : in out Integer) with Pre => N'Old > 0;
      with function Result_In_Pre return Integer
        with Pre => Result_In_Pre'Result > 0;
      with procedure Class (N : Integer) with Pre'Class => N > 0;
   package Shop is
      procedure Sell (N : Integer) with Pre => N;
   end Shop;

   package body Shop is
      procedure Sell (N : Integer) is null;
   end Shop;

   generic
      type T is abstract tagged private;
      with procedure Start (X : T) is abstract with Pre => True;
      with procedure Stop (X : T) is abstract with Post'Class => True;
   package Factory is
   end Factory;
begin
   null;
end Formals;
