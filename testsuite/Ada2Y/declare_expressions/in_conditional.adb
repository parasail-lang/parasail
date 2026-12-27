with Ada.Text_IO; use Ada.Text_IO;
with Ada.Finalization;
--  The object of a declare expression that is part of a conditional expression
--  still exists when the value of the conditional expression is used
procedure In_Conditional is
   package P is
      type T is new Ada.Finalization.Controlled with record
         N : Integer := 0;
      end record;
      overriding procedure Finalize (X : in out T);
      function Make (N : Integer) return T;
      function Val (X : T) return Integer is (X.N);
   end P;
   package body P is
      procedure Finalize (X : in out T) is
      begin
         if X.N /= 0 then
            Put_Line ("finalize" & X.N'Image);
            X.N := 0;
         end if;
      end Finalize;
      function Make (N : Integer) return T is
        (Ada.Finalization.Controlled with N => N);
   end P;
   use P;
   V : T;
   N : Integer := 1;
begin
   N := Val ((if N > 0 then (declare X : constant T := Make (60); begin X)
              else V));
   Put_Line ("then" & N'Image);
   N := Val ((if N = 0 then V
              else (declare X : constant T := Make (70); begin X)));
   Put_Line ("else" & N'Image);
end In_Conditional;
