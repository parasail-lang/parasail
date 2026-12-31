with Ada.Assertions; use Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
--  Contracts of formal subprograms with a default, of operators, and of
--  those that are actual subprograms of another generic unit, where both
--  contracts are checked
procedure Nested is
   generic
      type E is private;
      with function "=" (L, R : E) return Boolean is <>;
      with function Outer (L, R : E) return Boolean
        with Pre => L /= R;
   package Chain is
      function Eq (L, R : E) return Boolean;
   end Chain;

   package body Chain is
      generic
         with function Inner (L, R : E) return Boolean
           with Post => Inner'Result;
      function Ask (L, R : E) return Boolean;
      function Ask (L, R : E) return Boolean is (Inner (L, R));
      function Mine is new Ask (Outer);
      function Eq (L, R : E) return Boolean is (Mine (L, R));
   end Chain;

   function Less (L, R : Integer) return Boolean is (L < R);
   package C is new Chain (Integer, Outer => Less);

   generic
      with procedure Skip (N : in out Integer) is null
        with Pre => N > 0, Post => N > 1;
      with function "+" (L, R : Integer) return Integer is <>
        with Post => "+"'Result > L;
      with function "-" (R : Integer) return Integer is <>
        with Pre => R /= 0;
   procedure Defaults (N : Integer);

   procedure Defaults (N : Integer) is
      V : Integer := N;
   begin
      begin
         Skip (V);
         Put (" skipped");
      exception
         when Assertion_Error => Put (" Skip");
      end;
      begin
         Put (Integer'Image (V + V));
      exception
         when Assertion_Error => Put (" Plus");
      end;
      begin
         Put (Integer'Image (-V));
      exception
         when Assertion_Error => Put (" Minus");
      end;
      New_Line;
   end Defaults;

   procedure Go is new Defaults;
begin
   for I in 1 .. 3 loop
      begin
         Put_Line (Boolean'Image (C.Eq (I, 2)));
      exception
         when Assertion_Error => Put_Line ("Eq is wrong");
      end;
   end loop;
   for I in 0 .. 2 loop
      Go (I);
   end loop;
end Nested;
