with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  The policy that holds where the formal subprogram is declared decides,
--  RM 11.4.2 (10.6/6)
procedure Policies is
   package Checked is
      pragma Assertion_Policy (Check);
      generic
         with procedure Work (N : Integer) with Pre => N > 0;
      procedure Run (N : Integer);
   end Checked;

   package Ignored is
      pragma Assertion_Policy (Ignore);
      generic
         with procedure Work (N : Integer) with Pre => N > 0;
      procedure Run (N : Integer);
   end Ignored;

   package body Checked is
      procedure Run (N : Integer) is
      begin
         Work (N);
      end Run;
   end Checked;

   package body Ignored is
      procedure Run (N : Integer) is
      begin
         Work (N);
      end Run;
   end Ignored;

   procedure Show (N : Integer) is
   begin
      Put_Line ("Show" & N'Image);
   end Show;

   procedure Run_1 is new Checked.Run (Show);
   procedure Run_2 is new Ignored.Run (Show);
begin
   Run_2 (0);
   Run_1 (1);
   Run_1 (0);
exception
   when Assertion_Error => Put_Line ("Run_1 is wrong");
end Policies;
