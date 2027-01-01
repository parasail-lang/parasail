package Contract is
   type T is private;
   procedure P (X : T) with Pre => X.Count = 0;                 --  Error
   procedure Q (X : T) with Post => X.Count = 0;                --  Error
private
   type T is record Count : Integer := 0; end record;
   procedure R (X : T) with Pre => X.Count = 0;
end Contract;
