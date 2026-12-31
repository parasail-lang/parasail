--  Mistakes in the aspects Pre and Post of access-to-subprogram types, and of
--  plain subprograms, RM 6.1.1 (1/5, 27/5, 30/3)
procedure Access_Types is
   type Good is access function (N : Integer) return Integer
     with Pre => N > 0, Post => Good'Result > N'Old;
   type Kind is access procedure (N : Integer) with Pre => N;
   type Operator is access procedure (N : Integer) with Pre => N > True;
   type Old_In_Pre is access procedure (N : in out Integer)
     with Pre => N'Old > 0;
   type Result_In_Pre is access function return Integer
     with Pre => Result_In_Pre'Result > 0;
   type Other_Result is access function return Integer
     with Post => Good'Result > 0;
   type No_Function is access procedure
     with Post => No_Function'Result;
   type Class is access procedure (N : Integer) with Pre'Class => N > 0;
   type Object is access all Integer with Pre => True;

   function F (N : Integer) return Integer with Pre => F'Result > 0;
   function F (N : Integer) return Integer is (N);
   function G return Integer is (1) with Post => F'Result > 0;
   procedure P (N : in out Integer) with Pre => N'Old > 0;
   procedure P (N : in out Integer) is null;
   procedure R is null with Post => True;
   procedure Q with Post => Q'Result;
   procedure Q is null;
begin
   null;
end Access_Types;
