--  Each declaration or statement marked with ERROR is illegal

with Ada.Text_IO;
procedure Syntax_Rules is
   type Fixed is delta 0.1;                         --  ERROR
   type Mixed is array (1 .. 2, Integer range <>) of Integer;  --  ERROR
   Open : array (Integer range <>) of Integer;      --  ERROR
   procedure Default (X : in out Integer := 1) is null;        --  ERROR
   procedure Constrained (X : Integer range 1 .. 2) is null;   --  ERROR
   procedure "+" (X : Integer) is null;             --  ERROR
   task T is
      entry E;
      X : Integer;                                  --  ERROR
   end T;
   task body T is
   begin
      select
         accept E;
      or
         terminate;
      else                                          --  ERROR
         null;
      end select;
   end T;
   function No_Return return Integer is
   begin
      null;
   end No_Return;                                   --  ERROR
   A : array (1 .. 3) of Integer;
begin
   A := (others => 1, 2 => 3);                      --  ERROR
   A := (1 => 1, 2, 3);                             --  ERROR
   <<Here>> null;
   <<Here>> null;                                   --  ERROR
   terminate;                                       --  ERROR
   raise;                                           --  ERROR
exception
   when others => null;                             --  ERROR
   when Constraint_Error => raise;
end Syntax_Rules;
