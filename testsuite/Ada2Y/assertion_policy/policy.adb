with Ada.Assertions; use Ada.Assertions;
with Ada.Containers.Vectors;
with Ada.Text_IO; use Ada.Text_IO;
procedure Policy is
   --  Which assertions are checked, with each value of -assertions

   subtype Even is Integer with Dynamic_Predicate => Even mod 2 = 0;
   function Half (N : Integer) return Integer with Pre => N mod 2 = 0;
   function Half (N : Integer) return Integer is (N / 2);

   package Checked is
      pragma Assertion_Policy (Check);
      function Half (N : Integer) return Integer with Pre => N mod 2 = 0;
   end Checked;
   package body Checked is
      function Half (N : Integer) return Integer is (N / 2);
   end Checked;

   package Unchecked is
      pragma Assertion_Policy (Ignore);
      function Half (N : Integer) return Integer with Pre => N mod 2 = 0;
   end Unchecked;
   package body Unchecked is
      function Half (N : Integer) return Integer is (N / 2);
   end Unchecked;

   package Vectors is new Ada.Containers.Vectors (Positive, Integer);
   V : Vectors.Vector;

   procedure Try (What : String; Op : access procedure) is
   begin
      Op.all;
      Put_Line (What & ": no check");
   exception
      when Assertion_Error => Put_Line (What & ": checked");
      when Constraint_Error => Put_Line (What & ": Constraint_Error");
   end Try;

   N : Integer := 3;
   procedure Try_Assert is begin pragma Assert (N = 0); end Try_Assert;
   procedure Try_Pre is begin N := Half (3) + 2; end Try_Pre;
   procedure Try_Predicate is
      E : Even := 2;
   begin
      E := N;
   end Try_Predicate;
   procedure Try_Checked is begin N := Checked.Half (3) + 2; end Try_Checked;
   procedure Try_Unchecked is
   begin
      N := Unchecked.Half (3) + 2;
   end Try_Unchecked;
   procedure Try_Library is begin N := V.Element (7); end Try_Library;
begin
   Try ("Assert", Try_Assert'Access);
   Try ("precondition", Try_Pre'Access);
   Try ("predicate", Try_Predicate'Access);
   Try ("precondition, policy Check", Try_Checked'Access);
   Try ("precondition, policy Ignore", Try_Unchecked'Access);
   Try ("library", Try_Library'Access);
end Policy;
