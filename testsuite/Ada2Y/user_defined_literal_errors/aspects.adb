procedure Aspects is
   type T1 is record
      X : Integer;
   end record
     with Integer_Literal => Make;     --  wrong parameter type
   function Make (S : Wide_String) return T1 is ((X => 1));

   type T2 is record
      X : Integer;
   end record
     with String_Literal => Make;      --  wrong parameter type
   function Make (S : String) return T2 is ((X => 1));

   type T3 is range 0 .. 10
     with Integer_Literal => Make;     --  a numeric type
   function Make (S : String) return T3 is (1);

   type T4 is new String (1 .. 5)
     with String_Literal => Make;      --  a string type
   function Make (S : Wide_Wide_String) return T4 is ((others => ' '));

   type T5 is new Integer
     with Integer_Literal => Make;     --  a numeric type
   function Make (S : String) return T5 is (1);
begin
   null;
end Aspects;
