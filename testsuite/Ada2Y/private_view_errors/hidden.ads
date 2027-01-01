--  The full declaration of a private type is not visible before its place,
--  though it is in the same package (RM 7.3.1, 13.1.1 (11/3))
package Hidden is
   type T is private with Type_Invariant => T.Count = 0;        --  Error
   type Num is private;
   type Vec is private;
   function F1 (X : T) return Boolean is (X.Count = 0);         --  Error
   function F2 (X : Num) return Boolean is (X > X);             --  Error
   function F3 (X : Vec) return Integer is (X (1));             --  Error
   function F4 (X : Num) return Boolean is (X = X);
   package Inner is
      function F5 (X : T) return Boolean is (X.Count = 0);      --  Error
   end Inner;
private
   function F6 (X : T) return Boolean is (X.Count = 0);         --  Error
   type T is record Count : Integer := 0; end record;
   type Num is new Integer;
   type Vec is array (1 .. 2) of Integer;
   function F7 (X : T) return Boolean is (X.Count = 0);
   function F8 (X : Num) return Boolean is (X > X);
end Hidden;
