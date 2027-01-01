--  Rules for the conventions C_Variadic_n (RM B.3 (60.16))
procedure Errors is

   procedure P_1 (A, B : Integer)
     with Convention => C_Variadic_2;                               -- OK.
   procedure P_1 (A, B : Integer) is null;

   function F_2 (A : Integer; B : Integer) return Integer is (A + B)
     with Convention => C_Variadic_1;                               -- OK.

   procedure P_3
     with Convention => C_Variadic_0;                               -- OK.
   procedure P_3 is null;

   type Acc_4 is access procedure (A : Integer)
     with Convention => C_Variadic_1;                               -- OK.
   type Acc_5 is access function (A, B : Integer) return Integer
     with Convention => C_Variadic_1;                               -- OK.

   procedure P_6 (A, B : Integer)
     with Convention => C_Variadic_3;                               -- ERROR:
   procedure P_6 (A, B : Integer) is null;

   function F_7 return Integer is (3)
     with Convention => C_Variadic_1;                               -- ERROR:

   type Acc_8 is access procedure (A : Integer)
     with Convention => C_Variadic_2;                               -- ERROR:

   type Int is range 1 .. 10
     with Convention => C_Variadic_0;                               -- ERROR:

   type Rec is record
      C : Integer;
   end record
     with Convention => C_Variadic_1;                               -- ERROR:

   Obj : Integer
     with Convention => C_Variadic_0;                               -- ERROR:

begin
   null;
end Errors;
