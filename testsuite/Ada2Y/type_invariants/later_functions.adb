--  Contracts that call functions whose code is generated later, and which use
--  variables at several levels
with Ada.Assertions;
with Ada.Text_IO; use Ada.Text_IO;
procedure Later_Functions is
   Limit : Integer := 10;

   function In_Range (N : Integer) return Boolean;
   procedure Direct (N : Integer) with Pre => In_Range (N);
   procedure Direct (N : Integer) is null;
   function In_Range (N : Integer) return Boolean is (N <= Limit);

   procedure Level_2 (Extra : Integer) is
      Local : Integer := Extra;

      package Outer is
         type T is private with Type_Invariant => Is_Good (T);
         function Is_Good (X : T) return Boolean;
         function Make (N : Integer) return T;
         Offset : Integer := 1;

         package Inner is
            subtype Small is Integer with Dynamic_Predicate => Fits (Small);
            function Fits (N : Integer) return Boolean;
            function Cut (N : Integer) return Small is (N);
         private
            Bound : Integer := 5;
            function Fits (N : Integer) return Boolean is
              (N <= Bound + Offset + Local and N <= Limit);
         end Inner;
      private
         type T is record
            N : Integer := 0;
         end record;
         function Is_Good (X : T) return Boolean is
           (X.N + Offset <= Limit + Local);
         function Make (N : Integer) return T is ((N => N));
      end Outer;

      procedure Try (N : Integer) is
      begin
         declare
            X : Outer.T := Outer.Make (N);
         begin
            Put_Line (N'Image & " is good");
         end;
         Put_Line (Outer.Inner.Cut (N)'Image & " fits");
      exception
         when Ada.Assertions.Assertion_Error => Put_Line (N'Image & " fails");
      end Try;
   begin
      Try (3);
      Try (8);
      Try (13);
      Local := Local + 2;
      Try (8);
      if Extra < 2 then
         Level_2 (Extra + 1);
      end if;
      Limit := 9;
      Try (9);
   end Level_2;
begin
   Direct (10);
   begin
      Direct (11);
   exception
      when Ada.Assertions.Assertion_Error => Put_Line ("11 is out of range");
   end;
   Level_2 (1);
end Later_Functions;
