--  Mistakes in use clauses
with Ada.Text_IO; use Ada.Text_IO;
with Lp;
procedure Clause_Errors is
   V : Integer := 1;
   use Bogus;                   --  No such package
   use Lp.Iner;                 --  Inner
   use V;                       --  Not a package
   use Ada.Integer_Text_IO;     --  No with clause
begin
   null;
end Clause_Errors;
