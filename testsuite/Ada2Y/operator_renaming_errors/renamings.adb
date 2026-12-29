--  Renamings of operators that do not exist
procedure Renamings is
   package P is
      type T is new Integer;
      type R is record X : Integer; end record;
      function F (X : T) return T;
   end P;
   package body P is
      function F (X : T) return T is (X);
   end P;
   --  no "+" for R
   function "+" (L, R : P.R) return P.R renames P."+";
   --  other types
   function "+" (L, R : Integer) return P.T renames P."+";
   --  no "and" for integers
   function "and" (L, R : P.T) return P.T renames P."and";
   --  no "mod" for R
   function "mod" (L, R : P.R) return P.R renames P."mod";
   --  not declared
   function G (X : P.T) return P.T renames P.Nothing;
begin
   null;
end Renamings;
